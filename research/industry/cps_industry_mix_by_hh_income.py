"""
Do high-income workers have a different industry mix than low-income workers?
Income = CPS household income (HHINCOME, unadjusted for household size).

Data: CPS ASEC survey years 2015-2026 (same extract as cps_income_by_industry.py).
Sample: ASEC persons who worked last year (WORKLY == 2) with an industry last year
      (INDLY > 0), positive ASECWT, and HHINCOME not NIU (group-quarters residents
      have no household income and are dropped).
Groups: household-income quintiles among these workers, weighted by ASECWT, set
      separately within each survey year (so the pooled table needs no inflation
      adjustment). Ties in HHINCOME at a cutoff are broken at random (fixed seed)
      so each quintile holds exactly 20% of weighted workers.
Industry: INDLY grouped into Census major sectors (see cps_income_by_industry.py).

Table: for each year (and pooled), each sector's share of the workers in each
quintile (columns sum to 100 within a quintile), the sector's share of all
workers, the top-minus-bottom quintile difference in percentage points, and the
top/bottom ratio. The "ALL INDUSTRIES" row of each year carries:
  dissimilarity_index_Q1_Q5: share of workers who would have to change sector
      for the bottom and top quintiles to have the same mix (0 = identical,
      100 = no overlap).
  cramers_v: association of quintile with sector over all five quintiles
      (0 = none, 1 = perfect).
  chi2 / p-value: test of independence of quintile and sector, weights
      normalized to the sample size; ignores the survey design, so approximate.

Run:  module load SciPy-bundle/2024.05-gfbf-2024a
      python3 -P -s cps_industry_mix_by_hh_income.py [output_dir]
"""
import csv
import os
import sys

import numpy as np
import pandas as pd
from scipy import stats

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from cps_income_by_industry import ROOT, YEARS, SECTOR_ORDER, sector_of  # noqa: E402

VARS = ['YEAR', 'ASECFLAG', 'ASECWT', 'WORKLY', 'INDLY', 'HHINCOME']
OUT = sys.argv[1] if len(sys.argv) > 1 else os.path.dirname(os.path.abspath(__file__))
Q = ['Q1', 'Q2', 'Q3', 'Q4', 'Q5']


def read_year(y):
    d = f'{ROOT}/cps{y}_03s'
    spec = {r['var_name']: r for r in csv.DictReader(open(f'{d}/variables.csv'))}
    cols = [(int(spec[v]['start']) - 1, int(spec[v]['end'])) for v in VARS]
    df = pd.read_fwf(f'{d}/cps_{y}_03s.dat.gz', colspecs=cols, names=VARS, header=None,
                     compression='gzip', dtype='float64')
    for v in VARS:
        k = int(spec[v]['imp_decim'] or 0)
        if k:
            df[v] = df[v] / 10 ** k
    assert (df.YEAR == y).all()
    df = df[(df.ASECFLAG == 1) & (df.WORKLY == 2) & (df.INDLY > 0) & (df.ASECWT > 0)
            & (df.HHINCOME < 99999998)].copy()
    df['sector'] = df.INDLY.astype(int).map(sector_of)
    return df


def assign_quintiles(df, rng):
    d = df.assign(_tie=rng.random(len(df))).sort_values(['HHINCOME', '_tie'])
    mid = (d.ASECWT.cumsum() - 0.5 * d.ASECWT) / d.ASECWT.sum()
    d['quintile'] = pd.cut(mid, [0, .2, .4, .6, .8, 1], labels=Q, include_lowest=True).astype(str)
    return d.drop(columns='_tie')


def table_for(d, year_label, cutoffs):
    ct = d.pivot_table(index='sector', columns='quintile', values='ASECWT', aggfunc='sum', fill_value=0)
    ct = ct.reindex(index=[s for s in SECTOR_ORDER if s in ct.index], columns=Q, fill_value=0)
    n = d.groupby('sector').size().reindex(ct.index)
    pct = 100 * ct / ct.sum()
    rows = []
    for s in ct.index:
        r = {'year_survey': year_label, 'industry_sector': s, 'n_sample': int(n[s]),
             'all_workers_pct': 100 * ct.loc[s].sum() / ct.values.sum()}
        r.update({f'{q}_pct': pct.loc[s, q] for q in Q})
        r['Q5_minus_Q1_pp'] = pct.loc[s, 'Q5'] - pct.loc[s, 'Q1']
        r['Q5_over_Q1_ratio'] = pct.loc[s, 'Q5'] / pct.loc[s, 'Q1'] if pct.loc[s, 'Q1'] > 0 else np.nan
        rows.append(r)
    # summary row
    obs = ct.values * len(d) / ct.values.sum()  # weights normalized to sample size
    chi2, p, dof, _ = stats.chi2_contingency(obs, correction=False)
    v = np.sqrt(chi2 / (obs.sum() * (min(obs.shape) - 1)))
    r = {'year_survey': year_label, 'industry_sector': 'ALL INDUSTRIES', 'n_sample': len(d),
         'all_workers_pct': 100.0, **{f'{q}_pct': 100.0 for q in Q},
         'dissimilarity_index_Q1_Q5': 0.5 * np.abs(pct.Q5 - pct.Q1).sum(),
         'cramers_v': v, 'chi2': chi2, 'df': dof, 'p_value': p}
    r.update(cutoffs)
    rows.append(r)
    return rows


def main():
    rng = np.random.default_rng(20261202)
    rows, pooled = [], []
    for y in YEARS:
        d = assign_quintiles(read_year(y), rng)
        cut = {f'hhinc_cutoff_{a}_{b}': d[d.quintile == a].HHINCOME.max()
               for a, b in zip(Q[:-1], Q[1:])}
        rows += table_for(d, str(y), cut)
        pooled.append(d)
        print(f'{y}: {len(d):,} workers', flush=True)
    rows += table_for(pd.concat(pooled, ignore_index=True), '2015-2026 pooled', {})
    t = pd.DataFrame(rows)
    t.insert(1, 'income_year', t.year_survey.map(lambda s: str(int(s) - 1) if s.isdigit() else '2014-2025'))
    path = os.path.join(OUT, 'cps_industry_mix_by_hh_income_quintile.csv')
    t.to_csv(path, index=False, float_format='%.6g')
    print(f'wrote {path} ({len(t)} rows)')


if __name__ == '__main__':
    main()
