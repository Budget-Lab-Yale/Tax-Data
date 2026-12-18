"""
Is income related to industry in the CPS ASEC?

Data: Budget Lab common CPS ASEC extract (IPUMS), survey years 2015-2026
      /nfs/roberts/project/pi_nrs36/shared/raw_data/CPS-ASEC/cps_asec_common_v2
      Each March survey reports income and industry for the previous calendar year.

Sample (per income measure): ASEC persons who worked last year (WORKLY == 2),
      have an industry last year (INDLY > 0), positive person weight, and
      income > 0 for that measure.
Industry: INDLY (longest job last year; same reference year as income),
      grouped into Census major sectors by code range.
Weights: ASECWT.

Income measures (one output table each):
  wage     INCWAGE                        wage and salary income
  earnings INCWAGE + INCBUS + INCFARM     total earnings incl. self-employment
  total    INCTOT                         total personal income

Association statistic: industry is categorical, so the "correlation" is the
correlation ratio eta^2 = between-industry weighted sum of squares / total
weighted sum of squares (equivalently the R^2 of regressing income on industry
dummies; sqrt(eta^2) is the multiple correlation). Reported for income in
dollars and for log income. The F-test uses weights normalized to sum to the
sample size; it ignores the CPS's complex design, so p-values are approximate.

Pooled rows (year = "2015-2026 pooled"): no price index is applied, so dollars
are not comparable across years. Pooled rows use each person's income divided
by the weighted mean income of all workers in the same survey year (and, for
the log eta^2, log income minus that year's weighted mean log income). Dollar
columns are blank in pooled rows.

Run:  module load SciPy-bundle/2024.05-gfbf-2024a
      python3 -P -s cps_income_by_industry.py [output_dir]
"""
import csv
import os
import sys

import numpy as np
import pandas as pd
from scipy import stats

ROOT = '/nfs/roberts/project/pi_nrs36/shared/raw_data/CPS-ASEC/cps_asec_common_v2'
YEARS = range(2015, 2027)
VARS = ['YEAR', 'ASECFLAG', 'ASECWT', 'WORKLY', 'INDLY', 'INCWAGE', 'INCBUS', 'INCFARM', 'INCTOT']
OUT = sys.argv[1] if len(sys.argv) > 1 else os.path.dirname(os.path.abspath(__file__))

# Census industry code ranges (2012, 2017 and 2022 schemes share sector ranges)
SECTORS = [
    (170, 290, 'Agriculture, forestry, fishing, and hunting'),
    (370, 490, 'Mining, quarrying, and oil and gas extraction'),
    (570, 690, 'Utilities'),
    (770, 770, 'Construction'),
    (1070, 3990, 'Manufacturing'),
    (4070, 4590, 'Wholesale trade'),
    (4670, 5791, 'Retail trade'),
    (6070, 6390, 'Transportation and warehousing'),
    (6470, 6781, 'Information'),
    (6870, 6992, 'Finance and insurance'),
    (7070, 7190, 'Real estate and rental and leasing'),
    (7270, 7490, 'Professional, scientific, and technical services'),
    (7570, 7570, 'Management of companies and enterprises'),
    (7580, 7790, 'Administrative, support, and waste management services'),
    (7860, 7890, 'Educational services'),
    (7970, 8470, 'Health care and social assistance'),
    (8560, 8590, 'Arts, entertainment, and recreation'),
    (8660, 8690, 'Accommodation and food services'),
    (8770, 9290, 'Other services, except public administration'),
    (9370, 9590, 'Public administration'),
    (9670, 9890, 'Military'),
]
SECTOR_ORDER = [s[2] for s in SECTORS]

MEASURES = {
    'wage': 'Wage and salary income (INCWAGE)',
    'earnings': 'Total earnings (INCWAGE + INCBUS + INCFARM)',
    'total': 'Total personal income (INCTOT)',
}


def sector_of(code):
    for lo, hi, name in SECTORS:
        if lo <= code <= hi:
            return name
    raise ValueError(f'industry code {code} is outside every sector range')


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
    return df


def clean(df):
    # IPUMS not-in-universe / missing codes
    for v, codes in {'INCWAGE': [99999999, 99999998], 'INCBUS': [99999999, 99999998],
                     'INCFARM': [99999999, 99999998], 'INCTOT': [999999999, 999999998]}.items():
        df.loc[df[v].isin(codes), v] = np.nan
    df = df[(df.ASECFLAG == 1) & (df.WORKLY == 2) & (df.INDLY > 0) & (df.ASECWT > 0)].copy()
    df['sector'] = df.INDLY.astype(int).map(sector_of)
    df['wage'] = df.INCWAGE
    df['earnings'] = df[['INCWAGE', 'INCBUS', 'INCFARM']].sum(axis=1, min_count=3)
    df['total'] = df.INCTOT
    return df


def wquantile(x, w, qs):
    o = np.argsort(x)
    x, w = x[o], w[o]
    cw = np.cumsum(w) - 0.5 * w
    return np.interp(np.asarray(qs) * w.sum(), cw, x)


def eta2_test(y, w, groups):
    """Weighted correlation ratio and approximate F-test of equal group means."""
    wn = w * len(w) / w.sum()
    grand = np.average(y, weights=wn)
    sst = np.sum(wn * (y - grand) ** 2)
    g = pd.DataFrame({'y': y, 'w': wn, 'g': groups})
    g['wy'] = g.w * g.y
    a = g.groupby('g').agg(W=('w', 'sum'), WY=('wy', 'sum'))
    ssb = np.sum(a.W * (a.WY / a.W - grand) ** 2)
    k, n = len(a), len(y)
    df1, df2 = k - 1, n - k
    F = (ssb / df1) / ((sst - ssb) / df2)
    return ssb / sst, F, df1, df2, stats.f.sf(F, df1, df2)


def table_for(d, inc, year_label, dollars):
    """Rows for one year (or pooled): one per sector plus an all-industries summary row."""
    x, w = d[inc].to_numpy(), d.ASECWT.to_numpy()
    mean_all = np.average(x, weights=w)
    med_all = wquantile(x, w, [0.5])[0]
    rows = []
    for s in SECTOR_ORDER:
        m = (d.sector == s).to_numpy()
        if not m.any():
            continue
        xs, ws = x[m], w[m]
        p25, p50, p75 = wquantile(xs, ws, [0.25, 0.5, 0.75])
        mean = np.average(xs, weights=ws)
        rows.append({
            'year_survey': year_label, 'industry_sector': s,
            'n_sample': int(m.sum()), 'weighted_workers_millions': ws.sum() / 1e6,
            'share_of_workers_pct': 100 * ws.sum() / w.sum(),
            'mean': mean if dollars else np.nan, 'p25': p25 if dollars else np.nan,
            'median': p50 if dollars else np.nan, 'p75': p75 if dollars else np.nan,
            'mean_vs_all_workers': mean / mean_all, 'median_vs_all_workers': p50 / med_all,
        })
    # summary row
    e_lvl, F_lvl, df1, df2, p_lvl = eta2_test(x, w, d.sector.to_numpy())
    ly = d['_log'].to_numpy()
    e_log, F_log, _, _, p_log = eta2_test(ly, w, d.sector.to_numpy())
    p25, p50, p75 = wquantile(x, w, [0.25, 0.5, 0.75])
    rows.append({
        'year_survey': year_label, 'industry_sector': 'ALL INDUSTRIES',
        'n_sample': len(d), 'weighted_workers_millions': w.sum() / 1e6, 'share_of_workers_pct': 100.0,
        'mean': mean_all if dollars else np.nan, 'p25': p25 if dollars else np.nan,
        'median': p50 if dollars else np.nan, 'p75': p75 if dollars else np.nan,
        'mean_vs_all_workers': 1.0, 'median_vs_all_workers': 1.0,
        'eta2_levels': e_lvl, 'corr_ratio_eta_levels': np.sqrt(e_lvl), 'F_levels': F_lvl, 'p_value_levels': p_lvl,
        'eta2_log': e_log, 'corr_ratio_eta_log': np.sqrt(e_log), 'F_log': F_log, 'p_value_log': p_log,
        'df_between': df1, 'df_within': df2,
    })
    return rows


def main():
    os.makedirs(OUT, exist_ok=True)
    data = {}
    for y in YEARS:
        data[y] = clean(read_year(y))
        print(f'read {y}: {len(data[y]):,} workers with an industry', flush=True)

    cols = ['year_survey', 'income_year', 'industry_sector', 'n_sample', 'weighted_workers_millions',
            'share_of_workers_pct', 'mean', 'p25', 'median', 'p75', 'mean_vs_all_workers',
            'median_vs_all_workers', 'eta2_levels', 'corr_ratio_eta_levels', 'F_levels', 'p_value_levels',
            'eta2_log', 'corr_ratio_eta_log', 'F_log', 'p_value_log', 'df_between', 'df_within']
    summary = []
    for inc, label in MEASURES.items():
        rows, pooled = [], []
        for y in YEARS:
            d = data[y][data[y][inc] > 0].copy()
            d['_log'] = np.log(d[inc])
            rows += table_for(d, inc, str(y), dollars=True)
            # inflation-free version for pooling
            p = d[['sector', 'ASECWT']].copy()
            p['rel'] = d[inc] / np.average(d[inc], weights=d.ASECWT)
            p['_log'] = d['_log'] - np.average(d['_log'], weights=d.ASECWT)
            pooled.append(p)
        P = pd.concat(pooled, ignore_index=True)
        rows += table_for(P, 'rel', '2015-2026 pooled', dollars=False)
        t = pd.DataFrame(rows)
        t['income_year'] = t.year_survey.map(lambda s: str(int(s) - 1) if s.isdigit() else '2014-2025')
        t = t.reindex(columns=cols)
        path = os.path.join(OUT, f'cps_income_by_industry_{inc}.csv')
        t.to_csv(path, index=False, float_format='%.6g')
        print(f'wrote {path} ({len(t)} rows)')
        s = t[t.industry_sector == 'ALL INDUSTRIES'][['year_survey', 'n_sample', 'eta2_levels', 'eta2_log', 'p_value_levels', 'p_value_log']]
        s.insert(0, 'measure', label)
        summary.append(s)
    pd.concat(summary).to_csv(os.path.join(OUT, 'cps_income_by_industry_summary.csv'), index=False, float_format='%.6g')


if __name__ == '__main__':
    main()
