"""
Two more checks of the imputed industries (output/industry_imputation), tax years 2015-2023.

1. Self-employed: IRS Statistics of Income, nonfarm sole proprietorships, Table 1
   (shared raw_data/IRS-Ind/national/sole_prop/sp_t01_<year>.xls): number of Schedule C
   returns and net income less deficit, by SOI industrial sector (19 sectors).
   Compared with the file's people with Schedule C income (sole_prop1 / sole_prop2 != 0)
   by their imputed industry, two ways:
     all      everyone with Schedule C income (their industry is their longest job,
              often a wage job)
     main     people whose Schedule C income exceeds their wages (the business is
              their main work, so their industry should be the business's)
   Farms (BEA 111CA) are left out: SOI's table is nonfarm. Government codes have no SOI
   sector and SOI's "unclassified" row has no file equivalent; both are reported and left
   out of the shares.
   Concepts: SOI counts Schedule C returns (a person with two businesses counts twice);
   the file counts people.

2. Pay per worker: BLS Quarterly Census of Employment and Wages, national annual averages
   (data.bls.gov/cew/data/api/<year>/a/area/US000.csv, saved in source_data/qcew):
   average employment, total wages and average annual pay by NAICS industry and ownership,
   mapped to BEA summary codes. Compared with the file's wage earners by imputed industry:
   mean wage per wage earner, and each industry's pay relative to the all-industry average
   (the relative index is the fair comparison: QCEW divides wages by average jobs over the
   year, the file by people with any wages, many of them part-year).
   Also: QCEW shares of jobs and of wages by industry (wages without benefits, unlike the BEA
   compensation the file is calibrated to). QCEW does not cover the self-employed, the military,
   most railroad workers (railroad unemployment insurance) and many farm workers.

Run: module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
     PYTHONPATH=<dir with xlrd>:$PYTHONPATH python3 -P -s check_soi_qcew.py
"""
import os
import sys

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', 'industry_imputation'))
import impute_industry as imp  # noqa: E402

YEARS = range(2015, 2024)
SIDE = os.path.join(HERE, '..', 'industry_imputation', 'files')
SOI_DIR = '/nfs/roberts/project/pi_nrs36/shared/raw_data/IRS-Ind/national/sole_prop'
QCEW_DIR = os.path.join(HERE, 'source_data', 'qcew')
GOV = ['GFGD', 'GFGN', 'GFE', 'GSLG', 'GSLE']

# ------------------------------------------------------------------ SOI sectors
SOI_SECTORS = {
    'Agriculture, forestry, hunting, and fishing': ['113FF'],
    'Mining': ['211', '212', '213'],
    'Utilities': ['22'],
    'Construction': ['23'],
    'Manufacturing': ['321', '327', '331', '332', '333', '334', '335', '3361MV', '3364OT', '337', '339', '311FT',
                      '313TT', '315AL', '322', '323', '324', '325', '326'],
    'Wholesale trade': ['42'],
    'Retail trade': ['441', '445', '452', '4A0'],
    'Transportation and warehousing': ['481', '482', '483', '484', '485', '486', '487OS', '493'],
    'Information': ['511', '512', '513', '514'],
    'Finance and insurance': ['521CI', '523', '524', '525'],
    'Real estate and rental and leasing': ['HS', 'ORE', '532RL'],
    'Professional, scientific, and technical services': ['5411', '5415', '5412OP'],
    'Administrative, waste, and management of companies': ['55', '561', '562'],
    'Educational services': ['61'],
    'Health care and social assistance': ['621', '622', '623', '624'],
    'Arts, entertainment, and recreation': ['711AS', '713'],
    'Accommodation and food services': ['721', '722'],
    'Other services': ['81'],
}
SOI_ROW_START = {  # how each sector's label starts in SOI's Table 1 (first column, not indented)
    'Agriculture, forestry, hunting, and fishing': 'Agriculture', 'Mining': 'Mining', 'Utilities': 'Utilities',
    'Construction': 'Construction', 'Manufacturing': 'Manufacturing', 'Wholesale trade': 'Wholesale trade',
    'Retail trade': 'Retail trade', 'Transportation and warehousing': 'Transportation and warehousing',
    'Information': 'Information', 'Finance and insurance': 'Finance and insurance',
    'Real estate and rental and leasing': 'Real estate', 'Professional, scientific, and technical services': 'Professional',
    'Administrative, waste, and management of companies': 'Administrative', 'Educational services': 'Educational',
    'Health care and social assistance': 'Health care', 'Arts, entertainment, and recreation': 'Arts',
    'Accommodation and food services': 'Accommodation', 'Other services': 'Other services',
}


def read_soi(year):
    d = pd.read_excel(os.path.join(SOI_DIR, f'sp_t01_{year}.xls'), header=None)
    hdr = ' '.join(str(x) for x in d.iloc[2:4, 1]).replace('\n', ' ')
    assert 'Number' in hdr or 'returns' in hdr.lower(), hdr
    assert 'Net income less deficit' in str(d.iloc[3, 8]).replace('\n', ' '), d.iloc[3, 8]
    lab = d.iloc[:, 0].astype(str)
    top = [(i, l.strip()) for i, l in enumerate(lab) if i > 7 and not l.startswith(' ') and l != 'nan']
    rows = {}
    for sec, start in SOI_ROW_START.items():
        hit = [i for i, l in top if l.startswith(start)]
        assert len(hit) == 1, (year, sec, hit)
        rows[sec] = hit[0]
    allrow = [i for i, l in enumerate(lab) if l.strip().startswith('All nonfarm industries')]
    unc = [i for i, l in top if l.startswith('Unclassified')]
    num = lambda i, c: float(pd.to_numeric(d.iloc[i, c], errors='coerce') or 0)
    out = pd.DataFrame({'soi_returns': {s: num(i, 1) for s, i in rows.items()},
                        'soi_net_income': {s: num(i, 8) * 1e3 for s, i in rows.items()}})
    tot = {'returns': num(allrow[0], 1), 'net_income': num(allrow[0], 8) * 1e3,
           'unclassified_returns': num(unc[0], 1) if unc else 0.0}
    gap = abs(out.soi_returns.sum() + tot['unclassified_returns'] - tot['returns']) / tot['returns']
    assert gap < 0.01, f'{year}: SOI sectors do not add to the total ({gap:.3%})'
    return out, tot


# ------------------------------------------------------------------ QCEW -> BEA codes
def naics_to_bea(code, year):
    """Private-sector NAICS (3- or 4-digit string) -> BEA summary code; None if not mapped at this level."""
    c3 = code[:3]
    if code[:4] in ('5411',):
        return '5411'
    if code[:4] in ('5415',):
        return '5415'
    if c3 == '541':
        return '5412OP'
    if c3 == '336':
        return '3361MV' if code[:4] in ('3361', '3362', '3363') else '3364OT'
    simple = {'111': '111CA', '112': '111CA', '113': '113FF', '114': '113FF', '115': '113FF', '211': '211',
              '212': '212', '213': '213', '221': '22', '236': '23', '237': '23', '238': '23', '311': '311FT',
              '312': '311FT', '313': '313TT', '314': '313TT', '315': '315AL', '316': '315AL', '321': '321',
              '322': '322', '323': '323', '324': '324', '325': '325', '326': '326', '327': '327', '331': '331',
              '332': '332', '333': '333', '334': '334', '335': '335', '337': '337', '339': '339', '423': '42',
              '424': '42', '425': '42', '441': '441', '445': '445', '481': '481', '482': '482', '483': '483',
              '484': '484', '485': '485', '486': '486', '487': '487OS', '488': '487OS', '492': '487OS',
              '493': '493', '512': '512', '521': '521CI', '522': '521CI', '523': '523', '524': '524', '525': '525',
              '531': 'ORE', '532': '532RL', '533': '532RL', '551': '55', '561': '561', '562': '562', '611': '61',
              '621': '621', '622': '622', '623': '623', '624': '624', '711': '711AS', '712': '711AS', '713': '713',
              '721': '721', '722': '722', '811': '81', '812': '81', '813': '81', '814': '81'}
    if c3 in simple:
        return simple[c3]
    if year >= 2022:   # NAICS 2022: 455 general merchandise; information sector renumbered
        info = {'513': '511', '516': '513', '517': '513', '518': '514', '519': '514'}
        if c3 in info:
            return info[c3]
        if c3 == '455':
            return '452'
        if c3 in ('444', '449', '456', '457', '458', '459'):
            return '4A0'
    else:
        info = {'511': '511', '515': '513', '517': '513', '518': '514', '519': '514'}
        if c3 in info:
            return info[c3]
        if c3 == '452':
            return '452'
        if c3 in ('442', '443', '444', '446', '447', '448', '451', '453', '454'):
            return '4A0'
    return None


def read_qcew(year):
    q = pd.read_csv(os.path.join(QCEW_DIR, f'qcew_US000_{year}.csv'), dtype={'industry_code': str, 'own_code': str,
                                                                           'agglvl_code': str})
    q = q[q.size_code == 0]
    # private: 3-digit (agglvl 15), with 4-digit (16) for 336, 541
    p3 = q[(q.own_code == '5') & (q.agglvl_code == '15') & ~q.industry_code.isin(['336', '541'])]
    p4 = q[(q.own_code == '5') & (q.agglvl_code == '16') & q.industry_code.str[:3].isin(['336', '541'])]
    p = pd.concat([p3, p4])
    p = p.assign(bea=[naics_to_bea(c, year) for c in p.industry_code])
    unm = p[p.bea.isna()]
    priv_total = q[(q.own_code == '5') & (q.agglvl_code == '11')].annual_avg_emplvl.sum()
    assert unm.annual_avg_emplvl.sum() / priv_total < 0.01, unm[['industry_code', 'annual_avg_emplvl']]
    p = p[p.bea.notna()]
    # government: federal (own 1), state (2), local (3) at 3-digit
    g = q[q.own_code.isin(['1', '2', '3']) & (q.agglvl_code == '15')].copy()
    sle = ('221', '485', '488', '445', '713')   # state/local enterprises: utilities, transit, terminals, liquor, lotteries
    def gov_code(r):
        if r.own_code == '1':
            return 'GFE' if r.industry_code in ('491', '221') else 'GFG'
        return 'GSLE' if r.industry_code in sle else 'GSLG'
    g['bea'] = [gov_code(r) for r in g.itertuples()]
    allq = pd.concat([p, g])
    tot = q[(q.own_code == '0') & (q.agglvl_code == '10')]
    cover = allq.annual_avg_emplvl.sum() / tot.annual_avg_emplvl.sum()
    assert 0.98 < cover <= 1.001, f'{year}: QCEW pieces cover {cover:.3f} of total employment'
    return allq.groupby('bea')[['annual_avg_emplvl', 'total_annual_wages']].sum()


# ------------------------------------------------------------------ the file
def read_file(year):
    t = pq.read_table(f'{imp.FINAL}/{year}/taxsim/y{year}/tax_units_{year}.parquet',
                      columns=['id', 'weight', 'wages1', 'wages2', 'sole_prop1', 'sole_prop2']).to_pandas()
    s = pd.read_parquet(os.path.join(SIDE, f'industry_{year}.parquet'))
    t = t[t.weight > 0].merge(s, on='id', how='left', validate='one_to_one')
    rows = []
    for k in (1, 2):
        rows.append(pd.DataFrame({'wt': t.weight, 'wage': t[f'wages{k}'].fillna(0), 'sp': t[f'sole_prop{k}'].fillna(0),
                                  'industry': t[f'industry{k}']}))
    p = pd.concat(rows, ignore_index=True)
    p = p[p.industry.notna()]
    p['industry'] = p.industry.replace({'GFGD': 'GFG', 'GFGN': 'GFG'})
    return p


def main():
    names = pd.read_csv(imp.BEA_CSV, dtype={'bea_code': str}).drop_duplicates('bea_code').set_index('bea_code').bea_name
    names['GFG'] = 'Federal general government (defense + nondefense)'
    code_sector = {c: s for s, cs in SOI_SECTORS.items() for c in cs}
    soi_rows, soi_sum, q_rows, q_sum = [], [], [], []
    for y in YEARS:
        p = read_file(y)
        # ---- 1. SOI
        soi, tot = read_soi(y)
        sp = p[(p.sp != 0)].copy()
        sp['sector'] = sp.industry.map(code_sector)
        farm = sp.industry.eq('111CA')
        gov = sp.industry.isin(GOV + ['GFG'])
        res = soi.copy()
        for nm, m in (('all', sp.index == sp.index), ('main', (sp.sp.abs() > sp.wage).to_numpy())):
            x = sp[m & ~farm.to_numpy() & ~gov.to_numpy()]
            res[f'file_{nm}_people'] = x.groupby('sector').wt.sum().reindex(res.index).fillna(0)
            res[f'file_{nm}_net_income'] = (x.wt * x.sp).groupby(x.sector).sum().reindex(res.index).fillna(0)
            res[f'file_{nm}_people_share_pct'] = 100 * res[f'file_{nm}_people'] / res[f'file_{nm}_people'].sum()
            res[f'file_{nm}_income_share_pct'] = 100 * res[f'file_{nm}_net_income'] / res[f'file_{nm}_net_income'].sum()
            soi_sum_row = {f'{nm}_gov_people_share_pct': 100 * sp[m & gov.to_numpy()].wt.sum() / sp[m].wt.sum(),
                           f'{nm}_farm_people_share_pct': 100 * sp[m & farm.to_numpy()].wt.sum() / sp[m].wt.sum(),
                           f'{nm}_people_millions': sp[m].wt.sum() / 1e6}
            soi_sum.append({'year': y, 'version': nm, **soi_sum_row})
        res['soi_returns_share_pct'] = 100 * res.soi_returns / res.soi_returns.sum()
        res['soi_income_share_pct'] = 100 * res.soi_net_income / res.soi_net_income.sum()
        for nm in ('all', 'main'):
            res[f'file_{nm}_minus_soi_people_pp'] = res[f'file_{nm}_people_share_pct'] - res.soi_returns_share_pct
        res = res.reset_index(names='soi_sector').assign(year=y, soi_returns_total=tot['returns'],
                                                         soi_unclassified_returns=tot['unclassified_returns'])
        soi_rows.append(res)

        # ---- 2. QCEW
        q = read_qcew(y)
        w = p[p.wage > 0]
        f = w.groupby('industry').agg(file_workers=('wt', 'sum'))
        f['file_wages'] = (w.wt * w.wage).groupby(w.industry).sum()
        m = q.join(f, how='outer').fillna(0)
        m = m[m.index != 'HS']
        m['qcew_avg_pay'] = m.total_annual_wages / m.annual_avg_emplvl
        m['file_avg_wage'] = m.file_wages / m.file_workers
        m['qcew_pay_index'] = m.qcew_avg_pay / (m.total_annual_wages.sum() / m.annual_avg_emplvl.sum())
        m['file_pay_index'] = m.file_avg_wage / (m.file_wages.sum() / m.file_workers.sum())
        m['pay_index_ratio_file_over_qcew'] = m.file_pay_index / m.qcew_pay_index
        m['qcew_job_share_pct'] = 100 * m.annual_avg_emplvl / m.annual_avg_emplvl.sum()
        m['file_worker_share_pct'] = 100 * m.file_workers / m.file_workers.sum()
        m['qcew_wage_share_pct'] = 100 * m.total_annual_wages / m.total_annual_wages.sum()
        m['file_wage_share_pct'] = 100 * m.file_wages / m.file_wages.sum()
        m = m.reset_index(names='bea_code')
        m['bea_name'] = m.bea_code.map(names)
        m['year'] = y
        q_rows.append(m)
        ok = m[(m.annual_avg_emplvl > 0) & (m.file_workers > 0)]
        wt = ok.qcew_job_share_pct
        q_sum.append({
            'year': y,
            'corr_pay_index': np.corrcoef(ok.file_pay_index, ok.qcew_pay_index)[0, 1],
            'corr_log_pay_index': np.corrcoef(np.log(ok.file_pay_index), np.log(ok.qcew_pay_index))[0, 1],
            'job_weighted_mean_abs_pct_error_pay_index': 100 * np.average(np.abs(ok.pay_index_ratio_file_over_qcew - 1), weights=wt),
            'industries_pay_index_within_10pct': int((np.abs(ok.pay_index_ratio_file_over_qcew - 1) <= 0.10).sum()),
            'industries_compared': len(ok),
            'dissimilarity_workers_vs_qcew_jobs': 0.5 * np.abs(m.file_worker_share_pct - m.qcew_job_share_pct).sum(),
            'dissimilarity_wages_vs_qcew_wages': 0.5 * np.abs(m.file_wage_share_pct - m.qcew_wage_share_pct).sum(),
            'qcew_avg_pay_all': m.total_annual_wages.sum() / m.annual_avg_emplvl.sum(),
            'file_avg_wage_all': m.file_wages.sum() / m.file_workers.sum(),
        })
        print(f'{y}: done', flush=True)

    soi_t = pd.concat(soi_rows)
    soi_first = ['year', 'soi_sector', 'soi_returns', 'soi_returns_share_pct', 'file_all_people_share_pct',
             'file_main_people_share_pct', 'file_all_minus_soi_people_pp', 'file_main_minus_soi_people_pp',
             'soi_income_share_pct', 'file_all_income_share_pct', 'file_main_income_share_pct']
    soi_t = soi_t[soi_first + [c for c in soi_t.columns if c not in soi_first]]
    soi_t.to_csv(os.path.join(HERE, 'check_soi_sole_prop_by_sector.csv'), index=False, float_format='%.6g')
    ss = pd.DataFrame(soi_sum).groupby('year').agg(lambda s: s.dropna().iloc[0] if s.notna().any() else np.nan).reset_index()
    dis = soi_t.groupby('year').apply(lambda g: pd.Series({
        'dissimilarity_people_all_vs_soi_returns': 0.5 * g.file_all_minus_soi_people_pp.abs().sum(),
        'dissimilarity_people_main_vs_soi_returns': 0.5 * g.file_main_minus_soi_people_pp.abs().sum(),
        'dissimilarity_income_all_vs_soi': 0.5 * (g.file_all_income_share_pct - g.soi_income_share_pct).abs().sum(),
        'dissimilarity_income_main_vs_soi': 0.5 * (g.file_main_income_share_pct - g.soi_income_share_pct).abs().sum(),
        'soi_returns_millions': g.soi_returns_total.iloc[0] / 1e6}), include_groups=False).reset_index()
    ss = dis.merge(ss.drop(columns=['version']), on='year')
    ss.to_csv(os.path.join(HERE, 'check_soi_summary_by_year.csv'), index=False, float_format='%.6g')

    qt = pd.concat(q_rows)
    first = ['year', 'bea_code', 'bea_name', 'annual_avg_emplvl', 'file_workers', 'qcew_avg_pay', 'file_avg_wage',
             'qcew_pay_index', 'file_pay_index', 'pay_index_ratio_file_over_qcew', 'qcew_job_share_pct',
             'file_worker_share_pct', 'qcew_wage_share_pct', 'file_wage_share_pct']
    qt[first + ['total_annual_wages', 'file_wages']].to_csv(os.path.join(HERE, 'check_qcew_pay_by_industry.csv'),
                                                            index=False, float_format='%.6g')
    qs = pd.DataFrame(q_sum)
    qs.to_csv(os.path.join(HERE, 'check_qcew_summary_by_year.csv'), index=False, float_format='%.6g')

    pd.set_option('display.width', 250, 'display.max_colwidth', 45)
    print(ss.round(2).to_string(index=False))
    print(soi_t[soi_t.year == 2023][soi_first[1:]].round(2).to_string(index=False))
    print(qs.round(3).to_string(index=False))
    z = qt[qt.year == 2023].sort_values('pay_index_ratio_file_over_qcew')
    print(pd.concat([z.head(12), z.tail(12)])[['bea_code', 'bea_name', 'qcew_avg_pay', 'file_avg_wage', 'qcew_pay_index',
                                               'file_pay_index', 'pay_index_ratio_file_over_qcew', 'qcew_job_share_pct',
                                               'file_worker_share_pct']].round(2).to_string(index=False))


if __name__ == '__main__':
    main()
