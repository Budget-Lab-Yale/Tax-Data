"""
Check 3: who works in each industry. Sex, age and pay distribution by BEA industry in the tax file
(imputed industries, output/industry_imputation/files) against

  ACS 2023   American Community Survey 1-year PUMS, 2023 (shared raw_data/ACS-PUMS/2023), about 1.5 million
             workers; independent of the CPS the industries were drawn from. Tax year 2023.
  CPS        CPS ASEC, same income year as the tax year, 2015-2023 (the source of the draw; shows what the
             calibration changed).

Who is compared
  file  adults with wages > 0 or self-employment income != 0 (the people given an industry)
  ACS   worked in the past 12 months (WKL 1), with an industry (INDP), wages (WAGP) > 0 or self-employment
        income (SEMP) != 0; weights PWGTP; dollars adjusted with ADJINC
  CPS   workers last year with an industry, wages > 0 or business/farm income != 0 (as in the imputation)
  Pay statistics use wage earners only (wages > 0).

Concept differences: ACS industry is the current or most recent job, the CPS's is the longest job last year;
ACS income is the 12 months before the interview (spread over 2022-2023); the file's wages are W-2 wages.
Pay is compared both in dollars and as an index: industry median / all-industry median of the same source.

Measures by industry: share women, shares aged under 25 / 25-54 / 55+, wage p25 / median / p75, and the
industry's share of workers. Summary per source and year: worker-weighted mean absolute gaps.

Run: module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
     python3 -P -s check_demographics.py
"""
import os
import sys

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', 'industry_imputation'))
sys.path.insert(0, os.path.join(HERE, '..', 'bea_check'))
import impute_industry as imp  # noqa: E402
from cps_vs_bea import bea_crosswalk  # noqa: E402

ACS = '/nfs/roberts/project/pi_nrs36/shared/raw_data/ACS-PUMS/2023'
SIDE = os.path.join(HERE, '..', 'industry_imputation', 'files')
YEARS = range(2015, 2024)
COW_TO_CLASS = {1: 22, 2: 22, 3: 28, 4: 27, 5: 25, 6: 13, 7: 14, 8: 29}
ACS_COLS = ['PWGTP', 'AGEP', 'SEX', 'COW', 'INDP', 'WAGP', 'SEMP', 'WKL', 'ADJINC']


def wq(x, w, q):
    o = np.argsort(x)
    x, w = x[o], w[o]
    c = np.cumsum(w) - 0.5 * w
    return np.interp(np.asarray(q) * w.sum(), c, x)


def read_acs():
    parts = []
    for f in ('psam_pusa.csv', 'psam_pusb.csv'):
        d = pd.read_csv(os.path.join(ACS, f), usecols=ACS_COLS, dtype='float64')
        d = d[(d.WKL == 1) & d.INDP.notna() & d.COW.notna()]
        adj = d.ADJINC / 1e6
        d = d.assign(wage=d.WAGP.fillna(0) * adj, se=d.SEMP.fillna(0) * adj)
        d = d[(d.wage > 0) | (d.se != 0)]
        parts.append(d)
    d = pd.concat(parts, ignore_index=True)
    ind = d.INDP.astype(int).where(~d.INDP.between(9670, 9870), 9890)   # armed forces branches -> 9890
    cls = d.COW.astype(int).map(COW_TO_CLASS)
    d['industry'] = [bea_crosswalk(i, c) for i, c in zip(ind, cls)]
    return pd.DataFrame({'wt': d.PWGTP, 'age': d.AGEP, 'male': (d.SEX == 1).astype(int), 'wage': d.wage,
                         'industry': d.industry})


def read_file(year):
    t = pq.read_table(f'{imp.FINAL}/{year}/taxsim/y{year}/tax_units_{year}.parquet',
                      columns=['id', 'weight', 'age1', 'age2', 'male1', 'male2', 'wages1', 'wages2']).to_pandas()
    s = pd.read_parquet(os.path.join(SIDE, f'industry_{year}.parquet'))
    t = t[t.weight > 0].merge(s, on='id', how='left', validate='one_to_one')
    out = []
    for k in (1, 2):
        p = pd.DataFrame({'wt': t.weight, 'age': t[f'age{k}'], 'male': t[f'male{k}'], 'wage': t[f'wages{k}'].fillna(0),
                          'industry': t[f'industry{k}']})
        out.append(p[p.industry.notna()])
    p = pd.concat(out, ignore_index=True)
    return p[p.age.notna() & p.male.notna()]   # the 21 spouses with no age or sex are left out here


def profile(p, codes):
    """Per industry: share of workers, share women, age shares, wage p25/p50/p75 and median index."""
    p = p.copy()
    p['ageb'] = pd.cut(p.age, [-1, 24, 54, 200], labels=['under25', '25_54', '55plus'])
    tot = p.wt.sum()
    w = p[p.wage > 0]
    med_all = wq(w.wage.to_numpy(), w.wt.to_numpy(), [0.5])[0]
    rows = []
    for c in codes:
        x = p[p.industry == c]
        if x.empty:
            continue
        r = {'bea_code': c, 'n_sample': len(x), 'worker_share_pct': 100 * x.wt.sum() / tot,
             'women_pct': 100 * np.average(1 - x.male, weights=x.wt)}
        for b in ('under25', '25_54', '55plus'):
            r[f'age_{b}_pct'] = 100 * x.wt[x.ageb == b].sum() / x.wt.sum()
        xw = w[w.industry == c]
        if len(xw) >= 1:
            q25, q50, q75 = wq(xw.wage.to_numpy(), xw.wt.to_numpy(), [0.25, 0.5, 0.75])
            r.update({'wage_p25': q25, 'wage_median': q50, 'wage_p75': q75, 'median_index': q50 / med_all,
                      'n_wage_sample': len(xw)})
        rows.append(r)
    return pd.DataFrame(rows).set_index('bea_code')


def compare(f, b, label, year, names):
    m = f.join(b, lsuffix='_file', rsuffix=f'_{label}', how='inner')
    m['women_gap_pts'] = m.women_pct_file - m[f'women_pct_{label}']
    for a in ('under25', '25_54', '55plus'):
        m[f'age_{a}_gap_pts'] = m[f'age_{a}_pct_file'] - m[f'age_{a}_pct_{label}']
    m['median_ratio_file_over_bench'] = m.wage_median_file / m[f'wage_median_{label}']
    m['median_index_ratio'] = m.median_index_file / m[f'median_index_{label}']
    m.insert(0, 'bea_name', m.index.map(names))
    m.insert(0, 'benchmark', label)
    m.insert(0, 'year', year)
    wt = m[f'worker_share_pct_{label}']
    summ = {
        'year': year, 'benchmark': label, 'industries': len(m),
        'women_mean_abs_gap_pts': np.average(m.women_gap_pts.abs(), weights=wt),
        'age_under25_mean_abs_gap_pts': np.average(m.age_under25_gap_pts.abs(), weights=wt),
        'age_55plus_mean_abs_gap_pts': np.average(m.age_55plus_gap_pts.abs(), weights=wt),
        'median_index_mean_abs_pct_error': 100 * np.average((m.median_index_ratio - 1).abs(), weights=wt),
        'median_index_corr': np.corrcoef(m.median_index_file, m[f'median_index_{label}'])[0, 1],
        'women_share_corr': np.corrcoef(m.women_pct_file, m[f'women_pct_{label}'])[0, 1],
        'industries_women_within_5pts': int((m.women_gap_pts.abs() <= 5).sum()),
        'industries_median_index_within_10pct': int(((m.median_index_ratio - 1).abs() <= 0.10).sum()),
    }
    return m.reset_index(), summ


def main():
    bea = pd.read_csv(imp.BEA_CSV, dtype={'bea_code': str})
    names = bea.drop_duplicates('bea_code').set_index('bea_code').bea_name
    codes = [c for c in names.index if c not in ('HS', '525')]
    tabs, summ = [], []
    acs = read_acs()
    print(f'ACS 2023: {len(acs):,} workers, {acs.wt.sum() / 1e6:.1f} million weighted', flush=True)
    for y in YEARS:
        f = profile(read_file(y), codes)
        c = imp.read_cps(y)
        cp = profile(c[['wt', 'age', 'male', 'wage', 'industry']], codes)
        m, s = compare(f, cp, 'cps', y, names)
        tabs.append(m)
        summ.append(s)
        if y == 2023:
            m, s = compare(f, profile(acs, codes), 'acs', y, names)
            tabs.append(m)
            summ.append(s)
        print(f'{y}: done', flush=True)
    t = pd.concat(tabs, ignore_index=True)
    t.to_csv(os.path.join(HERE, 'check_demographics_by_industry.csv'), index=False, float_format='%.6g')
    s = pd.DataFrame(summ)
    s.to_csv(os.path.join(HERE, 'check_demographics_summary.csv'), index=False, float_format='%.6g')
    pd.set_option('display.width', 250, 'display.max_colwidth', 40)
    print(s.round(3).to_string(index=False))
    a = t[t.benchmark == 'acs'].sort_values('worker_share_pct_acs', ascending=False)
    print(a[['bea_code', 'bea_name', 'worker_share_pct_file', 'worker_share_pct_acs', 'women_pct_file', 'women_pct_acs',
             'age_under25_pct_file', 'age_under25_pct_acs', 'age_55plus_pct_file', 'age_55plus_pct_acs',
             'wage_median_file', 'wage_median_acs', 'median_index_ratio']].round(2).to_string(index=False))


if __name__ == '__main__':
    main()
