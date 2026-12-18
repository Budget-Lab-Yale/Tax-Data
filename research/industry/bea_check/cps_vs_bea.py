"""
Does CPS ASEC industry line up with BEA's summary Input-Output industries?

BEA side: Make table before redefinitions, summary level (71 industries), the
table the user linked (iTable appid 1602, MakeBR, SUM), from BEA's AllTablesIO.zip
(IOMake_Before_Redefinitions_PRO_1997-2023_Summary.xlsx). The Make table gives
each industry's output in dollars; it has no workers or pay. Compensation of
employees (row V001) comes from the matching Use table (before redefinitions,
summary), which shares the same 71 industry codes.

CPS side: ASEC survey years 2015-2024 (income years 2014-2023, the BEA years
available), workers last year (WORKLY == 2) with an industry (INDLY > 0).
Each worker's Census industry code + class of worker (CLASSWLY) is mapped to a
BEA summary code by bea_crosswalk() below.

Comparison per year and BEA industry: share of CPS wage and salary income
(INCWAGE) vs share of BEA compensation of employees; also CPS worker shares
and BEA output shares for reference.

Run: module purge; module load matplotlib/3.9.2-gfbf-2024a
     python3 -P -s cps_vs_bea.py <bea_summary_csv> <cps_pickle_dir> <out_dir>
"""
import os
import sys

import numpy as np
import pandas as pd

# Census industry code ranges (2012/2017/2022 Census schemes as used by IPUMS INDLY) -> BEA summary code.
# Private-sector mapping; government workers are remapped by class of worker afterwards.
RANGES = [
    (170, 180, '111CA'), (190, 290, '113FF'),
    (370, 370, '211'), (380, 480, '212'), (490, 490, '213'),
    (570, 690, '22'), (770, 770, '23'),
    (1070, 1390, '311FT'), (1470, 1590, '313TT'), (1670, 1790, '315AL'), (1870, 1890, '322'), (1990, 1990, '323'),
    (2070, 2090, '324'), (2170, 2290, '325'), (2370, 2390, '326'), (2470, 2590, '327'), (2670, 2770, '331'),
    (2780, 2990, '332'), (3070, 3291, '333'), (3365, 3390, '334'), (3470, 3490, '335'), (3570, 3570, '3361MV'),
    (3580, 3690, '3364OT'), (3770, 3875, '321'), (3895, 3895, '337'), (3960, 3990, '339'),
    (4070, 4590, '42'),
    (4670, 4691, '441'), (4970, 4991, '445'), (5380, 5392, '452'), (4692, 5791, '4A0'),  # 4A0 = other retail
    (6070, 6070, '481'), (6080, 6080, '482'), (6090, 6090, '483'), (6170, 6170, '484'), (6180, 6190, '485'),
    (6270, 6270, '486'), (6280, 6290, '487OS'), (6370, 6370, 'GFE'), (6380, 6380, '487OS'), (6390, 6390, '493'),
    (6470, 6490, '511'), (6570, 6590, '512'), (6670, 6671, '513'), (6672, 6672, '514'), (6680, 6690, '513'),
    (6695, 6781, '514'),
    (6870, 6890, '521CI'), (6970, 6970, '523'), (6990, 6992, '524'),
    (7070, 7072, 'ORE'), (7080, 7190, '532RL'),
    (7270, 7270, '5411'), (7380, 7380, '5415'), (7280, 7490, '5412OP'),
    (7570, 7570, '55'), (7580, 7780, '561'), (7790, 7790, '562'),
    (7860, 7890, '61'),
    (7970, 8180, '621'), (8190, 8192, '622'), (8270, 8290, '623'), (8370, 8470, '624'),
    (8560, 8570, '711AS'), (8580, 8590, '713'), (8660, 8670, '721'), (8680, 8690, '722'),
    (8770, 9290, '81'),
    (9370, 9580, 'GOV'), (9590, 9590, 'GFGD'), (9890, 9890, 'GFGD'),
]
# state/local government enterprises in BEA: utilities, transit, air/water terminals, liquor stores, gambling
SL_ENTERPRISE = [(570, 690), (6180, 6190), (6290, 6290), (4990, 4991), (8590, 8590)]


def private_code(ind):
    for lo, hi, c in RANGES:
        if lo <= ind <= hi:
            return c
    raise ValueError(f'unmapped industry code {ind}')


def bea_crosswalk(ind, classwly):
    """Census industry code + CPS class of worker -> BEA summary industry code."""
    c = private_code(ind)
    if classwly == 25:                       # federal
        if c in ('GFGD', 'GFE'):
            return c
        if 570 <= ind <= 690:                # TVA, Bonneville etc.
            return 'GFE'
        return 'GFGN'
    if classwly in (27, 28):                 # state / local
        if any(lo <= ind <= hi for lo, hi in SL_ENTERPRISE):
            return 'GSLE'
        return 'GSLG'
    if c == 'GOV':                           # public administration reported with a private class (rare)
        return 'GSLG'
    return c


def main(bea_csv, cps_dir, out):
    os.makedirs(out, exist_ok=True)
    bea = pd.read_csv(bea_csv, dtype={'bea_code': str})
    names = bea.drop_duplicates('bea_code').set_index('bea_code').bea_name
    rows = []
    for y in range(2015, 2025):
        d = pd.read_pickle(os.path.join(cps_dir, f'cps_{y}.pkl'))
        d = d[(d.ASECFLAG == 1) & (d.WORKLY == 2) & (d.INDLY > 0) & (d.ASECWT > 0)].copy()
        d.loc[d.INCWAGE >= 99999998, 'INCWAGE'] = 0
        d['bea_code'] = [bea_crosswalk(int(i), int(c)) for i, c in zip(d.INDLY, d.CLASSWLY)]
        d['wagebill'] = d.INCWAGE.clip(lower=0) * d.ASECWT
        d['emp_w'] = d.ASECWT * (d.CLASSWLY.isin([14, 22, 25, 27, 28]))   # employees (incl. incorporated SE)
        g = d.groupby('bea_code').agg(cps_workers=('ASECWT', 'sum'), cps_employees=('emp_w', 'sum'),
                                      cps_wages=('wagebill', 'sum'), n_sample=('ASECWT', 'size'))
        b = bea[bea.year == y - 1].set_index('bea_code')
        m = b.join(g, how='outer')
        assert set(g.index) <= set(b.index), f'CPS codes missing from BEA: {set(g.index) - set(b.index)}'
        m = m.fillna({'cps_workers': 0, 'cps_employees': 0, 'cps_wages': 0, 'n_sample': 0})
        m['income_year'] = y - 1
        m['cps_wage_share_pct'] = 100 * m.cps_wages / m.cps_wages.sum()
        m['bea_comp_share_pct'] = 100 * m.comp_employees_musd / m.comp_employees_musd.sum()
        m['bea_output_share_pct'] = 100 * m.output_musd / m.output_musd.sum()
        m['cps_worker_share_pct'] = 100 * m.cps_workers / m.cps_workers.sum()
        m['cps_wages_over_bea_comp'] = (m.cps_wages / 1e6) / m.comp_employees_musd
        rows.append(m.reset_index())
    t = pd.concat(rows, ignore_index=True)
    t['bea_name'] = t.bea_code.map(names)
    cols = ['income_year', 'bea_code', 'bea_name', 'n_sample', 'cps_workers', 'cps_worker_share_pct',
            'cps_wages', 'cps_wage_share_pct', 'comp_employees_musd', 'bea_comp_share_pct', 'cps_wages_over_bea_comp',
            'output_musd', 'bea_output_share_pct']
    t = t[cols]
    t.to_csv(os.path.join(out, 'cps_vs_bea_by_industry_year.csv'), index=False, float_format='%.6g')

    # summary per year: how close are the share distributions?
    s = t.groupby('income_year').apply(lambda g: pd.Series({
        'corr_wage_vs_comp_shares': np.corrcoef(g.cps_wage_share_pct, g.bea_comp_share_pct)[0, 1],
        'dissimilarity_wage_vs_comp': 0.5 * (g.cps_wage_share_pct - g.bea_comp_share_pct).abs().sum(),
        'aggregate_cps_wages_over_bea_comp': g.cps_wages.sum() / 1e6 / g.comp_employees_musd.sum(),
        'bea_industries_with_no_cps_workers': int((g.n_sample == 0).sum()),
    }), include_groups=False)
    s.to_csv(os.path.join(out, 'cps_vs_bea_summary_by_year.csv'), float_format='%.6g')
    print(s.round(3).to_string())
    last = t[t.income_year == 2023].copy()
    last['gap_pp'] = last.cps_wage_share_pct - last.bea_comp_share_pct
    pd.set_option('display.width', 250)
    print(last.sort_values('gap_pp')[['bea_code', 'bea_name', 'n_sample', 'cps_wage_share_pct', 'bea_comp_share_pct',
                                      'gap_pp', 'cps_wages_over_bea_comp']].round(2).to_string(index=False))


if __name__ == '__main__':
    main(*sys.argv[1:4])
