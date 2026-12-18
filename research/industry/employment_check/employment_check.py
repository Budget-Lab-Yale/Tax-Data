"""
Check the imputed industries against official employment counts.

Benchmarks (annual averages of jobs, establishment-based):
  BEA NIPA Table 6.4D  Full-time and part-time employees by industry (BEA's industry
                       groups, the same ones as the Input-Output summary codes, a few merged)
                       source: apps.bea.gov/national/Release/TXT/NipaDataA.txt
  BLS CES              Current Employment Statistics, all employees by supersector/sector,
                       annual average of the 12 monthly not-seasonally-adjusted values
                       source: api.bls.gov public API v2 (no key)

Compared with (tax years 2015-2023):
  file   wage earners (wages > 0) in the rebuild's tax files, by imputed industry
         (output/industry_imputation/files/industry_<year>.parquet), weighted
  CPS    CPS ASEC wage earners (INCWAGE > 0) in the same income year, by BEA code
         (crosswalk in output/bea_check/cps_vs_bea.py), weighted: the distribution before
         the BEA calibration

Concept differences (so compare shares first, levels second):
  - the benchmarks count average jobs over the year; a person with two jobs counts twice,
    in each job's industry. The file and the CPS count people who had any wages during the
    year, each in one industry (longest job).
  - BEA 6.4D includes the military; BLS CES does not, and CES excludes farms and most of
    agriculture (it covers logging inside mining and logging).

Run: module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
     python3 -P -s employment_check.py source_data   (BEA NipaDataA.txt and the BLS API reply, saved 2 Dec 2026)
"""
import json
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

# BEA I-O summary code -> NIPA Table 6.4D series (several codes share one line)
NIPA = {
    '111CA': 'N4205C', '113FF': 'N4206C', '211': 'N4208C', '212': 'N4209C', '213': 'N4210C', '22': 'N4211C',
    '23': 'N4212C', '321': 'N4215C', '327': 'N4216C', '331': 'N4217C', '332': 'N4218C', '333': 'N4219C',
    '334': 'N4220C', '335': 'N4221C', '3361MV': 'N4222C', '3364OT': 'N4223C', '337': 'N4224C', '339': 'N4225C',
    '311FT': 'N4227C', '313TT': 'N4228C', '315AL': 'N4229C', '322': 'N4230C', '323': 'N4231C', '324': 'N4232C',
    '325': 'N4233C', '326': 'N4234C', '42': 'N4235C', '441': 'N4239C', '445': 'N4240C', '452': 'N4241C',
    '4A0': 'N4242C', '481': 'N4244C', '482': 'N4245C', '483': 'N4246C', '484': 'N4247C', '485': 'N4248C',
    '486': 'N4249C', '487OS': 'N4250C', '493': 'N4251C', '511': 'N4253C', '512': 'N4254C', '513': 'N4255C',
    '514': 'N4256C', '521CI': 'N4258C', '523': 'N4259C', '524': 'N4260C', '525': 'N4261C',
    'HS': 'N4263C', 'ORE': 'N4263C', '532RL': 'N4264C', '5411': 'N4266C', '5415': 'N4267C', '5412OP': 'N4268C',
    '55': 'N4269C', '561': 'N4271C', '562': 'N4272C', '61': 'N4273C', '621': 'N4275C', '622': 'N4290C',
    '623': 'N4291C', '624': 'N4292C', '711AS': 'N4294C', '713': 'N4295C', '721': 'N4297C', '722': 'N4298C',
    '81': 'N4299C',
    'GFGD': 'A4278C', 'GFGN': 'A4278C',      # federal general government (civilian + military)
    'GFE': 'B4281C', 'GSLG': 'A4283C', 'GSLE': 'B4286C',
}
NIPA_LABEL = {'N4263C': 'Real estate (HS + ORE)', 'A4278C': 'Federal general government (GFGD + GFGN)'}

# BEA code -> BLS CES sector (None = outside CES: farms, forestry/fishing)
CES = {
    'CEU1000000001': ('Mining and logging', ['211', '212', '213']),
    'CEU2000000001': ('Construction', ['23']),
    'CEU3000000001': ('Manufacturing', ['321', '327', '331', '332', '333', '334', '335', '3361MV', '3364OT', '337',
                                        '339', '311FT', '313TT', '315AL', '322', '323', '324', '325', '326']),
    'CEU4142000001': ('Wholesale trade', ['42']),
    'CEU4200000001': ('Retail trade', ['441', '445', '452', '4A0']),
    'CEU4300000001': ('Transportation and warehousing', ['481', '482', '483', '484', '485', '486', '487OS', '493']),
    'CEU4422000001': ('Utilities', ['22']),
    'CEU5000000001': ('Information', ['511', '512', '513', '514']),
    'CEU5552000001': ('Finance and insurance', ['521CI', '523', '524', '525']),
    'CEU5553000001': ('Real estate and rental and leasing', ['HS', 'ORE', '532RL']),
    'CEU6054000001': ('Professional, scientific, and technical services', ['5411', '5415', '5412OP']),
    'CEU6055000001': ('Management of companies and enterprises', ['55']),
    'CEU6056000001': ('Administrative and waste services', ['561', '562']),
    'CEU6561000001': ('Educational services (private)', ['61']),
    'CEU6562000001': ('Health care and social assistance', ['621', '622', '623', '624']),
    'CEU7071000001': ('Arts, entertainment, and recreation', ['711AS', '713']),
    'CEU7072000001': ('Accommodation and food services', ['721', '722']),
    'CEU8000000001': ('Other services', ['81']),
    'CEU9091000001': ('Federal government', ['GFGD', 'GFGN', 'GFE']),
    'STATE_LOCAL': ('State and local government', ['GSLG', 'GSLE']),
}


def load_nipa(path):
    d = pd.read_csv(path, dtype=str)
    d.columns = ['series', 'year', 'value']
    d = d[d.series.isin(set(NIPA.values())) & d.year.astype(int).isin(YEARS)]
    d['value'] = d.value.str.replace(',', '').astype(float) * 1e3   # thousands of persons
    return d.assign(year=d.year.astype(int)).pivot(index='series', columns='year', values='value')


def load_ces(path):
    j = json.load(open(path))
    assert j['status'] == 'REQUEST_SUCCEEDED', j.get('message')
    rows = []
    for s in j['Results']['series']:
        for o in s['data']:
            if o['period'].startswith('M') and o['period'] != 'M13':
                rows.append((s['seriesID'], int(o['year']), float(o['value']) * 1e3))
    d = pd.DataFrame(rows, columns=['series', 'year', 'value'])
    n = d.groupby(['series', 'year']).size()
    assert (n == 12).all(), 'a CES series-year without 12 months'
    a = d.groupby(['series', 'year']).value.mean().unstack()
    a.loc['STATE_LOCAL'] = a.loc['CEU9092000001'] + a.loc['CEU9093000001']
    return a


def file_wage_earners(year):
    t = pq.read_table(f'{imp.FINAL}/{year}/taxsim/y{year}/tax_units_{year}.parquet',
                      columns=['id', 'weight', 'wages1', 'wages2']).to_pandas()
    s = pd.read_parquet(os.path.join(SIDE, f'industry_{year}.parquet'))
    t = t[t.weight > 0].merge(s, on='id', how='left', validate='one_to_one')
    out = []
    for k in (1, 2):
        m = t[f'wages{k}'].fillna(0) > 0
        assert t.loc[m, f'industry{k}'].notna().all(), f'wage earner {k} without an industry'
        out.append(t.loc[m].groupby(f'industry{k}').weight.sum())
    return pd.concat(out).groupby(level=0).sum()


def cps_wage_earners(income_year):
    p = imp.read_cps(income_year)
    p = p[p.wage > 0]
    return p.groupby('industry').wt.sum()


def compare(file_s, cps_s, bench, groups, labels):
    """groups: dict group_key -> list of BEA codes; bench: Series group_key -> jobs."""
    rows = []
    for g, codes in groups.items():
        rows.append({'group': g, 'industry': labels[g],
                     'file_workers': file_s.reindex(codes).fillna(0).sum(),
                     'cps_workers': cps_s.reindex(codes).fillna(0).sum(),
                     'benchmark_jobs': bench[g]})
    r = pd.DataFrame(rows)
    for c in ('file_workers', 'cps_workers', 'benchmark_jobs'):
        r[c.replace('workers', 'share_pct').replace('jobs', 'share_pct')] = 100 * r[c] / r[c].sum()
    r['file_minus_benchmark_pp'] = r.file_share_pct - r.benchmark_share_pct
    r['cps_minus_benchmark_pp'] = r.cps_share_pct - r.benchmark_share_pct
    r['file_over_benchmark_level'] = r.file_workers / r.benchmark_jobs
    return r


def main(dl):
    nipa = load_nipa(os.path.join(dl, 'NipaDataA.txt'))
    ces = load_ces(os.path.join(dl, 'bls_ces_2014_2023.json'))
    bea_names = pd.read_csv(imp.BEA_CSV, dtype={'bea_code': str}).drop_duplicates('bea_code').set_index('bea_code').bea_name
    nipa_groups, nipa_labels = {}, {}
    for code, ser in NIPA.items():
        nipa_groups.setdefault(ser, []).append(code)
        nipa_labels[ser] = NIPA_LABEL.get(ser, f'{bea_names.get(code, code)} ({code})')
    ces_groups = {k: v[1] for k, v in CES.items()}
    ces_labels = {k: v[0] for k, v in CES.items()}

    det, sec, summ = [], [], []
    for y in YEARS:
        f = file_wage_earners(y)
        c = cps_wage_earners(y)
        a = compare(f, c, nipa[y], nipa_groups, nipa_labels).assign(year=y)
        b = compare(f, c, ces[y], ces_groups, ces_labels).assign(year=y)
        det.append(a)
        sec.append(b)
        summ.append({
            'year': y,
            'file_wage_earners_millions': f.sum() / 1e6, 'cps_wage_earners_millions': c.sum() / 1e6,
            'bea_employees_millions': nipa.loc[list(nipa_groups), y].sum() / 1e6,
            'bls_ces_jobs_millions_excl_agriculture': ces.loc[list(ces_groups), y].sum() / 1e6,
            'bea_detail_dissimilarity_file': 0.5 * a.file_minus_benchmark_pp.abs().sum(),
            'bea_detail_dissimilarity_cps': 0.5 * a.cps_minus_benchmark_pp.abs().sum(),
            'bea_detail_corr_file': np.corrcoef(a.file_share_pct, a.benchmark_share_pct)[0, 1],
            'bea_detail_corr_cps': np.corrcoef(a.cps_share_pct, a.benchmark_share_pct)[0, 1],
            'bls_sector_dissimilarity_file': 0.5 * b.file_minus_benchmark_pp.abs().sum(),
            'bls_sector_dissimilarity_cps': 0.5 * b.cps_minus_benchmark_pp.abs().sum(),
        })
        print(f'{y}: done', flush=True)
    cols = ['year', 'group', 'industry', 'file_workers', 'cps_workers', 'benchmark_jobs', 'file_share_pct',
            'cps_share_pct', 'benchmark_share_pct', 'file_minus_benchmark_pp', 'cps_minus_benchmark_pp',
            'file_over_benchmark_level']
    pd.concat(det)[cols].to_csv(os.path.join(HERE, 'check_vs_bea_employees_by_industry.csv'), index=False, float_format='%.6g')
    pd.concat(sec)[cols].to_csv(os.path.join(HERE, 'check_vs_bls_ces_by_sector.csv'), index=False, float_format='%.6g')
    s = pd.DataFrame(summ)
    s.to_csv(os.path.join(HERE, 'check_summary_by_year.csv'), index=False, float_format='%.6g')
    pd.set_option('display.width', 250)
    print(s.round(3).to_string(index=False))
    last = pd.concat(sec)
    print(last[last.year == 2023][['industry', 'file_share_pct', 'cps_share_pct', 'benchmark_share_pct',
                                   'file_minus_benchmark_pp', 'cps_minus_benchmark_pp']].round(2).to_string(index=False))
    d = pd.concat(det)
    d = d[d.year == 2023].sort_values('file_minus_benchmark_pp')
    print(pd.concat([d.head(8), d.tail(8)])[['industry', 'file_share_pct', 'cps_share_pct', 'benchmark_share_pct',
                                              'file_minus_benchmark_pp', 'cps_minus_benchmark_pp']].round(2).to_string(index=False))


if __name__ == '__main__':
    main(sys.argv[1])
