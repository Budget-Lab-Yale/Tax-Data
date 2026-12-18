"""
Builds industry_summary_2023.tex (and the PDF with pdflatex): summary statistics of the tax file with the
imputed industry variable (version 2), tax year 2023, compared with the benchmarks used in the verification.

Sources
  tax file    rebuild Tax-Simulator file 2023 + output/industry_imputation/files/industry_2023.parquet
  CPS         ASEC 2024 survey (income year 2023), shared cps_asec_common_v2; workers with an industry
  ACS         2023 1-year PUMS (shared raw_data/ACS-PUMS/2023)
  BEA         NIPA Table 6.4D employees (output/industry_imputation/targets/bea_employees.csv)
  BLS         CES payroll jobs (output/employment_check/check_vs_bls_ces_by_sector.csv)
  QCEW        average pay (output/verification2/check_qcew_pay_by_industry.csv)
  checks      output/verification_tables/*.csv

Run: module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
     python3 -P -s make_summary_doc.py
     module purge; module load texlive/20240312-GCC-13.3.0; pdflatex industry_summary_2023.tex (twice)
"""
import csv
import os
import sys

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

HERE = os.path.dirname(os.path.abspath(__file__))
OUTPUT = os.path.join(HERE, '..')
sys.path.insert(0, os.path.join(OUTPUT, 'industry_imputation'))
sys.path.insert(0, os.path.join(OUTPUT, 'bea_check'))
sys.path.insert(0, os.path.join(OUTPUT, 'verification3'))
import impute_industry as imp  # noqa: E402
from cps_vs_bea import bea_crosswalk  # noqa: E402
import check_demographics as cd  # noqa: E402

YEAR = 2023
TAB = os.path.join(HERE, 'tables')
SEED = 20261203
Q = ['Q1', 'Q2', 'Q3', 'Q4', 'Q5']

# sectors: BEA summary codes grouped like BLS supersectors (+ agriculture), government by level
SECTORS = [
    ('Agriculture, forestry, fishing', ['111CA', '113FF']),
    ('Mining', ['211', '212', '213']),
    ('Utilities', ['22']),
    ('Construction', ['23']),
    ('Manufacturing', ['321', '327', '331', '332', '333', '334', '335', '3361MV', '3364OT', '337', '339', '311FT',
                       '313TT', '315AL', '322', '323', '324', '325', '326']),
    ('Wholesale trade', ['42']),
    ('Retail trade', ['441', '445', '452', '4A0']),
    ('Transportation and warehousing', ['481', '482', '483', '484', '485', '486', '487OS', '493']),
    ('Information', ['511', '512', '513', '514']),
    ('Finance and insurance', ['521CI', '523', '524', '525']),
    ('Real estate, rental and leasing', ['HS', 'ORE', '532RL']),
    ('Professional and technical services', ['5411', '5415', '5412OP']),
    ('Management of companies', ['55']),
    ('Administrative and waste services', ['561', '562']),
    ('Educational services (private)', ['61']),
    ('Health care and social assistance', ['621', '622', '623', '624']),
    ('Arts, entertainment, recreation', ['711AS', '713']),
    ('Accommodation and food services', ['721', '722']),
    ('Other services', ['81']),
    ('Federal government', ['GFGD', 'GFGN', 'GFE']),
    ('State and local government', ['GSLG', 'GSLE']),
]
CODE_SECTOR = {c: s for s, cs in SECTORS for c in cs}
SECTOR_ORDER = [s for s, _ in SECTORS]
BLS_NAME = {  # employment_check CES labels -> sector names here
    'Mining and logging': 'Mining', 'Construction': 'Construction', 'Manufacturing': 'Manufacturing',
    'Wholesale trade': 'Wholesale trade', 'Retail trade': 'Retail trade',
    'Transportation and warehousing': 'Transportation and warehousing', 'Utilities': 'Utilities',
    'Information': 'Information', 'Finance and insurance': 'Finance and insurance',
    'Real estate and rental and leasing': 'Real estate, rental and leasing',
    'Professional, scientific, and technical services': 'Professional and technical services',
    'Management of companies and enterprises': 'Management of companies',
    'Administrative and waste services': 'Administrative and waste services',
    'Educational services (private)': 'Educational services (private)',
    'Health care and social assistance': 'Health care and social assistance',
    'Arts, entertainment, and recreation': 'Arts, entertainment, recreation',
    'Accommodation and food services': 'Accommodation and food services', 'Other services': 'Other services',
    'Federal government': 'Federal government', 'State and local government': 'State and local government'}


# ------------------------------------------------------------------ data
def wq(x, w, q):
    o = np.argsort(x, kind='stable')
    x, w = x[o], w[o]
    c = np.cumsum(w) - 0.5 * w
    return np.interp(np.asarray(q) * w.sum(), c, x)


def quintiles(x, w, rng):
    """Equal-weight quintiles of x (ties broken at random, fixed seed), labels Q1..Q5."""
    o = np.lexsort((rng.random(len(x)), x))
    cw = np.cumsum(w[o]) - 0.5 * w[o]
    q = np.minimum((cw / w.sum() * 5).astype(int), 4)
    out = np.empty(len(x), dtype=object)
    out[o] = np.array(Q)[q]
    return out


def file_people():
    t = pq.read_table(f'{imp.FINAL}/{YEAR}/taxsim/y{YEAR}/tax_units_{YEAR}.parquet',
                      columns=['id', 'weight', 'age1', 'age2', 'male1', 'male2', 'wages1', 'wages2', 'sole_prop1',
                               'sole_prop2', 'farm1', 'farm2', 'part_se1', 'part_se2']).to_pandas()
    s = pd.read_parquet(os.path.join(OUTPUT, 'industry_imputation', 'files', f'industry_{YEAR}.parquet'))
    t = t[t.weight > 0].merge(s, on='id', how='left', validate='one_to_one')
    out = []
    for k in (1, 2):
        se = t[f'sole_prop{k}'].fillna(0) + t[f'farm{k}'].fillna(0) + t[f'part_se{k}'].fillna(0)
        w = t[f'wages{k}'].fillna(0)
        p = pd.DataFrame({'wt': t.weight, 'age': t[f'age{k}'], 'male': t[f'male{k}'], 'wage': w, 'se': se,
                          'sp': t[f'sole_prop{k}'].fillna(0), 'earn': w + se, 'industry': t[f'industry{k}']})
        out.append(p[p.industry.notna()])
    p = pd.concat(out, ignore_index=True)
    p['group'] = np.select([(p.wage > 0) & ~(p.se > p.wage), p.sp != 0], ['wage', 'se_c'], 'se_other')
    return p


def cps_people():
    """CPS income year 2023 workers with an industry, own earnings and household income."""
    y = YEAR + 1
    d = f'{imp.CPS_ROOT}/cps{y}_03s'
    spec = {r['var_name']: r for r in csv.DictReader(open(f'{d}/variables.csv'))}
    vs = imp.CPS_VARS + ['HHINCOME']
    cols = [(int(spec[v]['start']) - 1, int(spec[v]['end'])) for v in vs]
    df = pd.read_fwf(f'{d}/cps_{y}_03s.dat.gz', colspecs=cols, names=vs, header=None, compression='gzip',
                     dtype='float64')
    for v in vs:
        k = int(spec[v]['imp_decim'] or 0)
        if k:
            df[v] = df[v] / 10 ** k
    for v in ['INCWAGE', 'INCBUS', 'INCFARM']:
        df.loc[df[v] >= 99999998, v] = 0
    df['wage'], df['se'] = df.INCWAGE, df.INCBUS + df.INCFARM
    df = df[(df.ASECFLAG == 1) & (df.WORKLY == 2) & (df.INDLY > 0) & (df.ASECWT > 0) & ((df.wage > 0) | (df.se != 0))]
    df = df.assign(industry=[bea_crosswalk(int(i), int(c)) for i, c in zip(df.INDLY, df.CLASSWLY)])
    return pd.DataFrame({'wt': df.ASECWT, 'age': df.AGE, 'male': (df.SEX == 1).astype(int), 'wage': df.wage,
                         'se': df.se, 'earn': df.wage + df.se, 'industry': df.industry,
                         'hhinc': df.HHINCOME.where(df.HHINCOME < 99999998)})


# ------------------------------------------------------------------ aggregation
def by_group(p, key, keys):
    """Per group: people, share, women, ages, wage quantiles (wage earners), earnings quintile shares."""
    rows = []
    tot = p.wt.sum()
    for k in keys:
        x = p[p[key] == k]
        if x.empty:
            rows.append({'key': k})
            continue
        r = {'key': k, 'people_m': x.wt.sum() / 1e6, 'share': 100 * x.wt.sum() / tot, 'n': len(x),
             'women': 100 * np.average(1 - x.male[x.male.notna()], weights=x.wt[x.male.notna()]),
             'u25': 100 * x.wt[x.age < 25].sum() / x.wt.sum(), 'a55': 100 * x.wt[x.age >= 55].sum() / x.wt.sum()}
        w = x[x.wage > 0]
        if len(w):
            r.update(dict(zip(['p25', 'p50', 'p75'], wq(w.wage.to_numpy(), w.wt.to_numpy(), [0.25, .5, .75]))))
            r['mean_wage'] = np.average(w.wage, weights=w.wt)
        for col in ('eq', 'hq'):
            if col in x and x[col].notna().any():
                y = x[x[col].notna()]
                s = y.groupby(col).wt.sum().reindex(Q, fill_value=0)
                for q in Q:
                    r[f'{col}_{q}'] = 100 * s[q] / s.sum()
        rows.append(r)
    return pd.DataFrame(rows).set_index('key')


# ------------------------------------------------------------------ LaTeX helpers
def esc(s):
    return str(s).replace('&', r'\&').replace('%', r'\%').replace('$', r'\$').replace('_', r'\_').replace('#', r'\#')


def f(v, d=1, dollars=False, sign=False):
    if v is None or (isinstance(v, float) and np.isnan(v)):
        return '--'
    if dollars:
        return f'{v / 1e3:,.1f}'
    if round(v, d) == 0:
        v = 0.0
    s = f'{v:+,.{d}f}' if sign else f'{v:,.{d}f}'
    return s.replace('-', '$-$') if s.startswith('-') else s


def table(name, caption, label, header, rows, colspec, notes, landscape=False, long=False, groups=None, size=r'\small'):
    """Writes tables/<name>.tex: booktabs table (or longtable) with a header row block and notes."""
    lines = []
    if landscape:
        lines.append(r'\begin{landscape}')
    if long:
        lines += [size, r'\setlength{\tabcolsep}{4pt}', rf'\begin{{longtable}}{{{colspec}}}',
                  rf'\caption{{{caption}}}\label{{{label}}}\\', r'\toprule'] + header + [r'\midrule', r'\endfirsthead',
                  rf'\multicolumn{{{header[-1].count("&") + 1}}}{{l}}{{\emph{{(continued)}}}}\\',
                  r'\toprule'] + header + [r'\midrule', r'\endhead', r'\bottomrule', r'\endfoot']
        lines += rows
        lines += [r'\end{longtable}']
        lines += [r'\vspace{-0.8em}', r'\noindent\begin{minipage}{\linewidth}\footnotesize ' + notes + r'\end{minipage}', r'\normalsize']
    else:
        lines += [r'\begin{table}[!htbp]', r'\centering', size, r'\setlength{\tabcolsep}{4pt}',
                  rf'\caption{{{caption}}}\label{{{label}}}', r'\begin{threeparttable}',
                  rf'\begin{{tabular}}{{{colspec}}}', r'\toprule'] + header + [r'\midrule'] + rows + [
                  r'\bottomrule', r'\end{tabular}', r'\begin{tablenotes}[flushleft]\footnotesize',
                  r'\item ' + notes, r'\end{tablenotes}', r'\end{threeparttable}', r'\end{table}']
    if landscape:
        lines.append(r'\end{landscape}')
    open(os.path.join(TAB, f'{name}.tex'), 'w').write('\n'.join(lines).replace("\\'", "'") + '\n')


# ------------------------------------------------------------------ main
def main():
    os.makedirs(TAB, exist_ok=True)
    rng = np.random.default_rng(SEED)
    names = pd.read_csv(imp.BEA_CSV, dtype={'bea_code': str}).drop_duplicates('bea_code').set_index('bea_code').bea_name
    codes = [c for c in names.index if c not in ('HS', '525')]

    fp, cp, ap = file_people(), cps_people(), cd.read_acs()
    print(f'file {fp.wt.sum() / 1e6:.1f}m, CPS {cp.wt.sum() / 1e6:.1f}m, ACS {ap.wt.sum() / 1e6:.1f}m', flush=True)
    for p in (fp, cp, ap):
        p['sector'] = p.industry.map(CODE_SECTOR)
    fp['eq'] = quintiles(fp.earn.to_numpy(), fp.wt.to_numpy(), rng)
    cp['eq'] = quintiles(cp.earn.to_numpy(), cp.wt.to_numpy(), rng)
    h = cp.hhinc.notna().to_numpy()
    cp['hq'] = None
    cp.loc[h, 'hq'] = quintiles(cp.hhinc.to_numpy()[h], cp.wt.to_numpy()[h], rng)
    fcut = wq(fp.earn.to_numpy(), fp.wt.to_numpy(), [.2, .4, .6, .8])
    ccut = wq(cp.earn.to_numpy(), cp.wt.to_numpy(), [.2, .4, .6, .8])
    hcut = wq(cp.hhinc.to_numpy()[h], cp.wt.to_numpy()[h], [.2, .4, .6, .8])

    agg = {}
    for lvl, key, keys in (('sector', 'sector', SECTOR_ORDER), ('code', 'industry', codes)):
        agg[lvl] = {n: by_group(p, key, keys) for n, p in (('file', fp), ('cps', cp), ('acs', ap))}

    # official benchmarks
    emp = pd.read_csv(os.path.join(OUTPUT, 'industry_imputation', 'targets', 'bea_employees.csv'))
    emp = emp[emp.year == YEAR]
    bea_sector = {s: 0.0 for s in SECTOR_ORDER}
    bea_code = {}
    for r in emp.itertuples():
        cs = r.codes.split('|')
        bea_sector[CODE_SECTOR[cs[0]]] += r.employees
        live = [c for c in cs if c in codes]
        for c in live:   # a line holding several codes: split by the file's workers (only for display)
            bea_code[c] = r.employees / len(live) if len(live) == 1 else np.nan
    bea_line = {r.nipa_name: r.employees for r in emp.itertuples()}
    bls = pd.read_csv(os.path.join(OUTPUT, 'employment_check', 'check_vs_bls_ces_by_sector.csv'))
    bls = bls[bls.year == YEAR].assign(sector=lambda d: d.industry.map(BLS_NAME)).set_index('sector').benchmark_jobs
    qc = pd.read_csv(os.path.join(OUTPUT, 'verification2', 'check_qcew_pay_by_industry.csv'), dtype={'bea_code': str})
    qc = qc[qc.year == YEAR]
    qc['sector'] = qc.bea_code.replace({'GFG': 'GFGN'}).map(CODE_SECTOR)
    q_sec = qc.groupby('sector')[['annual_avg_emplvl', 'total_annual_wages']].sum()
    q_sec['pay'] = q_sec.total_annual_wages / q_sec.annual_avg_emplvl
    q_code = qc.set_index('bea_code')
    q_code = q_code.assign(pay=q_code.total_annual_wages / q_code.annual_avg_emplvl)

    F, C, A = agg['sector']['file'], agg['sector']['cps'], agg['sector']['acs']
    tot_bea, tot_bls = sum(bea_sector.values()), bls.sum()

    # ---------------- Table 1: groups and totals
    g = fp.groupby('group').wt.sum() / 1e6
    t1 = [
        rf'Wage earners & {f(g.get("wage", 0))} & {f(100 * g.get("wage", 0) / g.sum())} & BEA employees (jobs) & {f(tot_bea / 1e6)} \\',
        rf'Mainly self-employed, Schedule C & {f(g.get("se_c", 0))} & {f(100 * g.get("se_c", 0) / g.sum())} & BLS payroll jobs (excl.\ farms, military) & {f(tot_bls / 1e6)} \\',
        rf'Mainly self-employed, other & {f(g.get("se_other", 0))} & {f(100 * g.get("se_other", 0) / g.sum())} & ACS workers & {f(ap.wt.sum() / 1e6)} \\',
        r'\midrule',
        rf'All people with an industry & {f(g.sum())} & 100.0 & CPS workers & {f(cp.wt.sum() / 1e6)} \\',
    ]
    table('t1_groups', 'People with an industry in the 2023 tax file, and benchmark totals', 'tab:groups',
          [r'Tax file group & Millions & \% & Benchmark & Millions \\'], t1, 'lrrlr',
          r'Tax file: adults (filer or spouse) with wages $>0$ or self-employment income $\neq 0$, weighted. '
          r'Wage earners have wages $>0$ and wages $\geq$ self-employment income; ``mainly self-employed'' have no wages or '
          r'self-employment income above wages. BEA: NIPA Table 6.4D full-time and part-time employees (annual average jobs, '
          r'includes the military). BLS: Current Employment Statistics, annual average of monthly jobs. ACS: 2023 1-year PUMS, '
          r'worked in the past 12 months. CPS: ASEC 2024, worked in 2023. Official counts are jobs (a second job counts again); '
          r'the tax file, ACS and CPS count people.')

    # ---------------- Table 2: people by sector
    rows = []
    for s in SECTOR_ORDER:
        fx = F.loc[s]
        wage_m = fp[(fp.sector == s) & (fp.group == 'wage')].wt.sum() / 1e6
        se_m = fp[(fp.sector == s) & (fp.group != 'wage')].wt.sum() / 1e6
        rows.append(rf'{esc(s)} & {f(fx.people_m, 2)} & {f(wage_m, 2)} & {f(se_m, 2)} & {f(fx.share)} & '
                    rf'{f(100 * bea_sector[s] / tot_bea)} & {f(100 * bls[s] / tot_bls) if s in bls else "--"} & '
                    rf'{f(A.loc[s].share)} & {f(C.loc[s].share)} \\')
    rows += [r'\midrule', rf'All & {f(F.people_m.sum(), 1)} & {f(fp[fp.group == "wage"].wt.sum() / 1e6, 1)} & '
             rf'{f(fp[fp.group != "wage"].wt.sum() / 1e6, 1)} & 100.0 & 100.0 & 100.0 & 100.0 & 100.0 \\']
    hdr = [r' & \multicolumn{4}{c}{Tax file} & \multicolumn{4}{c}{Share of workers (\%)} \\',
           r'\cmidrule(lr){2-5}\cmidrule(lr){6-9}',
           r'Sector & All (m) & Wage (m) & Self-emp.\ (m) & Share (\%) & BEA & BLS & ACS & CPS \\']
    table('t2_people_sector', 'Number of people by sector, tax file and benchmarks, 2023', 'tab:people',
          hdr, rows, 'lrrrrrrrr',
          r'Tax file columns: millions of people with an industry; wage earners and the mainly self-employed. '
          r'Benchmark shares: BEA Table 6.4D employees; BLS CES payroll jobs (no farms, so agriculture is blank and the other '
          r'shares are over the covered sectors); ACS 2023 and CPS (income year 2023) workers, by the same BEA crosswalk. '
          r'The tax file was calibrated to BEA employee counts for wage earners and to IRS Schedule C returns for the mainly '
          r'self-employed with Schedule C income, so it includes the self-employed while BEA and BLS do not.', size=r'\footnotesize')

    # ---------------- Table 3: own-earnings quintiles by sector, file vs CPS
    rows = []
    for s in SECTOR_ORDER:
        a, b = F.loc[s], C.loc[s]
        rows.append(esc(s) + ' & ' + ' & '.join(f(a[f'eq_{q}']) for q in Q) + rf' & {f(a.eq_Q5 - a.eq_Q1, 1, sign=True)} & '
                    + ' & '.join(f(b[f'eq_{q}']) for q in Q) + rf' & {f(b.eq_Q5 - b.eq_Q1, 1, sign=True)} \\')
    hdr = [r' & \multicolumn{6}{c}{Tax file: own earnings} & \multicolumn{6}{c}{CPS: own earnings} \\',
           r'\cmidrule(lr){2-7}\cmidrule(lr){8-13}',
           r'Sector & Q1 & Q2 & Q3 & Q4 & Q5 & Q5$-$Q1 & Q1 & Q2 & Q3 & Q4 & Q5 & Q5$-$Q1 \\']
    cuts = lambda c: ', '.join(f'\\${v / 1e3:,.0f}k' for v in c)
    table('t3_earn_quintiles', r"Distribution of each sector's workers across own-earnings quintiles, 2023 (\% of the sector's workers)",
          'tab:earnq', hdr, rows, 'l' + 'r' * 12,
          r'Own earnings = the person\'s wages plus self-employment income (Schedule C, farm and partnership SE earnings in the '
          r'tax file; INCBUS + INCFARM in the CPS). Quintiles are set among all workers with an industry in each source, so each '
          r'quintile holds 20\% of workers; each row sums to 100. 20\% in every quintile would mean no relationship between '
          rf'sector and earnings. Cutoffs: tax file {cuts(fcut)}; CPS {cuts(ccut)}. Q5$-$Q1 in percentage points.',
          landscape=True)

    # ---------------- Table 4: CPS household-income quintiles vs own earnings
    rows = []
    for s in SECTOR_ORDER:
        a, b = F.loc[s], C.loc[s]
        rows.append(esc(s) + ' & ' + ' & '.join(f(b[f'hq_{q}']) for q in Q) + rf' & {f(b.hq_Q5 - b.hq_Q1, 1, sign=True)} & '
                    rf'{f(b.eq_Q5 - b.eq_Q1, 1, sign=True)} & {f(a.eq_Q5 - a.eq_Q1, 1, sign=True)} \\')
    hdr = [r' & \multicolumn{6}{c}{CPS: household income (different concept)} & \multicolumn{2}{c}{Q5$-$Q1, own earnings} \\',
           r'\cmidrule(lr){2-7}\cmidrule(lr){8-9}',
           r'Sector & Q1 & Q2 & Q3 & Q4 & Q5 & Q5$-$Q1 & CPS & Tax file \\']
    table('t4_hh_quintiles', r"CPS household-income quintiles by sector (as in the earlier analysis), 2023, against own-earnings quintiles",
          'tab:hhq', hdr, rows, 'l' + 'r' * 8,
          r'Household income = CPS HHINCOME (workers in group quarters have none and are left out); quintiles set among CPS '
          rf'workers, as in the earlier household-income analysis but for income year 2023 only. Cutoffs: {cuts(hcut)}. '
          r'Household and own-earnings quintiles rank people differently (a low-paid worker with a high-earning spouse is low on '
          r'own earnings, high on household income), so household income spreads sectors less. The tax file has no households, '
          r'so its column uses own earnings.')

    # ---------------- Table 5: pay
    rows = []
    allq = q_sec.total_annual_wages.sum() / q_sec.annual_avg_emplvl.sum()
    allf = np.average(fp[fp.wage > 0].wage, weights=fp[fp.wage > 0].wt)
    fmed = wq(fp[fp.wage > 0].wage.to_numpy(), fp[fp.wage > 0].wt.to_numpy(), [.5])[0]
    amed = wq(ap[ap.wage > 0].wage.to_numpy(), ap[ap.wage > 0].wt.to_numpy(), [.5])[0]
    for s in SECTOR_ORDER:
        a, b = F.loc[s], A.loc[s]
        qp = q_sec.pay.get(s, np.nan)
        rows.append(rf'{esc(s)} & {f(a.mean_wage, dollars=True)} & {f(qp, dollars=True)} & '
                    rf'{f(a.mean_wage / allf, 2)} & {f(qp / allq, 2)} & {f(a.p25, dollars=True)} & {f(b.p25, dollars=True)} & '
                    rf'{f(a.p50, dollars=True)} & {f(b.p50, dollars=True)} & {f(a.p75, dollars=True)} & {f(b.p75, dollars=True)} \\')
    rows += [r'\midrule', rf'All & {f(allf, dollars=True)} & {f(allq, dollars=True)} & 1.00 & 1.00 & -- & -- & '
             rf'{f(fmed, dollars=True)} & {f(amed, dollars=True)} & -- & -- \\']
    hdr = [r' & \multicolumn{2}{c}{Mean (\$000)} & \multicolumn{2}{c}{Relative mean} & \multicolumn{2}{c}{P25 (\$000)} & '
           r'\multicolumn{2}{c}{Median (\$000)} & \multicolumn{2}{c}{P75 (\$000)} \\',
           r'\cmidrule(lr){2-3}\cmidrule(lr){4-5}\cmidrule(lr){6-7}\cmidrule(lr){8-9}\cmidrule(lr){10-11}',
           r'Sector & File & QCEW & File & QCEW & File & ACS & File & ACS & File & ACS \\']
    table('t5_pay', 'Wages of wage earners by sector, tax file against QCEW and the ACS, 2023', 'tab:pay', hdr, rows,
          'l' + 'r' * 10,
          r'Wage earners: wages $>0$. QCEW: total wages / average monthly jobs (wages per job-year), so its levels exceed the '
          r'file\'s wages per person with any wages (many part-year); compare the relative means (sector / all sectors of the '
          r'same source). QCEW excludes farms\' many uncovered workers, the military and most railroad workers. ACS wages are '
          r'for the 12 months before the interview, adjusted to 2023 dollars (ADJINC).', landscape=True)

    # ---------------- Table 6: who works where
    rows = []
    for s in SECTOR_ORDER:
        a, b = F.loc[s], C.loc[s]
        rows.append(rf'{esc(s)} & {f(a.women)} & {f(b.women)} & {f(a.u25)} & {f(b.u25)} & {f(a.a55)} & {f(b.a55)} \\')
    allw = lambda p: (100 * p.wt[p.male == 0].sum() / p.wt.sum(), 100 * p.wt[p.age < 25].sum() / p.wt.sum(),
                      100 * p.wt[p.age >= 55].sum() / p.wt.sum())
    fa, aa = allw(fp[fp.male.notna()]), allw(cp)
    rows += [r'\midrule', rf'All & {f(fa[0])} & {f(aa[0])} & {f(fa[1])} & {f(aa[1])} & {f(fa[2])} & {f(aa[2])} \\']
    hdr = [r' & \multicolumn{2}{c}{Women (\%)} & \multicolumn{2}{c}{Under 25 (\%)} & \multicolumn{2}{c}{55 and over (\%)} \\',
           r'\cmidrule(lr){2-3}\cmidrule(lr){4-5}\cmidrule(lr){6-7}',
           r'Sector & File & CPS & File & CPS & File & CPS \\']
    table('t6_demog', "Who works in each sector: sex and age, tax file against the CPS, 2023", 'tab:demog', hdr, rows,
          'l' + 'r' * 6,
          r'All people with an industry (wage earners and the self-employed). CPS: ASEC 2024 (income year 2023), workers last '
          r'year with an industry and wages $>0$ or business/farm income $\neq 0$, the same CPS as Tables~\ref{tab:people}--\ref{tab:hhq}. '
          r'The CPS is the source of the industry draw (pooled with income years 2022 and 2024), so this is not an independent '
          r'check: differences show what calibrating to BEA and IRS totals changed. The whole tax file has fewer workers under 25 '
          r'and more aged 55 and over than the CPS (bottom row); this comes from the tax file itself, not the industry draw. 21 '
          r'spouses with no age or sex in the tax file are left out.')

    # ---------------- Table 7: verification summary
    ov = pd.read_csv(os.path.join(OUTPUT, 'verification_tables', 'overview_2023.csv'))
    rows = []
    for r in ov.itertuples():
        d = 2 if 'orrelation' in r[2] else 0 if r[2].startswith('Industries') else 1
        v1 = '--' if pd.isna(r[3]) else f(r[3], d)
        v2 = f(r[4], d)
        rows.append(rf'{esc(r[1])} & {esc(r[2])} & {v1} & {v2} & {esc(r[5])} \\')
    table('t7_verification', 'Verification of the industry variable against outside data, 2023', 'tab:verif',
          [r'Benchmark & Measure & Version 1 & Version 2 & Better \\'], rows, r'>{\raggedright\arraybackslash}p{3.4cm}>{\raggedright\arraybackslash}p{7.6cm}rrl',
          r'Version 1 calibrated wage earners\' industries to BEA compensation only. Version 2 (current) calibrates wage earners to '
          r'BEA employees and compensation, and the mainly self-employed with Schedule C income to IRS Schedule C returns and net '
          r'income. BEA and IRS are calibration targets of version 2; BLS, QCEW and the ACS are independent checks. Mismatch = share '
          r'of workers (or income) that would have to change industry to match the benchmark.', size=r'\footnotesize')

    # ---------------- Appendix tables (69 industries)
    Fc, Cc, Ac = agg['code']['file'], agg['code']['cps'], agg['code']['acs']
    order = sorted(codes, key=lambda c: (SECTOR_ORDER.index(CODE_SECTOR[c]), c))
    rows, last = [], None
    for c in order:
        if CODE_SECTOR[c] != last:
            if last is not None:
                rows.append(r'\addlinespace[2pt]')
            rows.append(rf'\multicolumn{{8}}{{l}}{{\textit{{{esc(CODE_SECTOR[c])}}}}} \\')
            last = CODE_SECTOR[c]
        a = Fc.loc[c]
        be = bea_code.get(c, np.nan)
        rows.append(rf'\quad {esc(names[c])} & {esc(c)} & {f(a.people_m, 2)} & {f(a.share, 2)} & '
                    rf'{f(100 * be / tot_bea, 2) if not np.isnan(be) else "--"} & {f(Ac.loc[c].share, 2)} & '
                    rf'{f(Cc.loc[c].share, 2)} & {f(a.n, 0)} \\')
    table('a1_people_code', 'Number of people by BEA industry, 2023', 'tab:a_people',
          [r'Industry & Code & File (m) & File (\%) & BEA (\%) & ACS (\%) & CPS (\%) & Records \\'], rows,
          r'>{\raggedright\arraybackslash}p{5.6cm}lrrrrrr',
          r'BEA: Table 6.4D employees; ``--\'\' where a 6.4D line covers several codes (real estate HS + ORE; federal general '
          r'government GFGD + GFGN). Records: unweighted tax-file people.', long=True, size=r'\footnotesize')

    rows, last = [], None
    for c in order:
        if CODE_SECTOR[c] != last:
            if last is not None:
                rows.append(r'\addlinespace[2pt]')
            rows.append(rf'\multicolumn{{9}}{{l}}{{\textit{{{esc(CODE_SECTOR[c])}}}}} \\')
            last = CODE_SECTOR[c]
        a, b = Fc.loc[c], Cc.loc[c]
        rows.append(rf'\quad {esc(names[c])} & ' + ' & '.join(f(a[f'eq_{q}']) for q in Q) +
                    rf' & {f(a.eq_Q5 - a.eq_Q1, 1, sign=True)} & {f(b.eq_Q5 - b.eq_Q1, 1, sign=True)} & '
                    rf'{f(b.hq_Q5 - b.hq_Q1, 1, sign=True) if "hq_Q5" in b and not pd.isna(b.hq_Q5) else "--"} \\')
    table('a2_quint_code', r"Own-earnings quintiles by BEA industry, 2023 (\% of the industry's workers)", 'tab:a_quint',
          [r' & \multicolumn{6}{c}{Tax file: own earnings} & \multicolumn{2}{c}{CPS: Q5$-$Q1} \\',
           r'\cmidrule(lr){2-7}\cmidrule(lr){8-9}',
           r'Industry & Q1 & Q2 & Q3 & Q4 & Q5 & Q5$-$Q1 & Earnings & Household \\'], rows, r'>{\raggedright\arraybackslash}p{7.0cm}rrrrrrrr',
          r'As Table~\ref{tab:earnq}; CPS columns: Q5$-$Q1 for own earnings and for household income (Table~\ref{tab:hhq}). '
          r'CPS cells for small industries rest on few cases.', long=True, size=r'\footnotesize')

    rows, last = [], None
    for c in order:
        if CODE_SECTOR[c] != last:
            if last is not None:
                rows.append(r'\addlinespace[2pt]')
            rows.append(rf'\multicolumn{{11}}{{l}}{{\textit{{{esc(CODE_SECTOR[c])}}}}} \\')
            last = CODE_SECTOR[c]
        a, b = Fc.loc[c], Ac.loc[c]
        qk = 'GFG' if c in ('GFGD', 'GFGN') else c
        qp = q_code.pay.get(qk, np.nan)
        rows.append(rf'\quad {esc(names[c])} & {f(a.mean_wage, dollars=True)} & {f(qp, dollars=True)} & '
                    rf'{f(a.p50, dollars=True)} & {f(b.p50, dollars=True)} & {f(a.women)} & {f(b.women)} & '
                    rf'{f(a.u25)} & {f(b.u25)} & {f(a.a55)} & {f(b.a55)} \\')
    table('a3_pay_demog_code', 'Pay and who works where by BEA industry, 2023', 'tab:a_pay',
          [r' & \multicolumn{2}{c}{Mean wage (\$000)} & \multicolumn{2}{c}{Median wage (\$000)} & \multicolumn{2}{c}{Women (\%)} & '
           r'\multicolumn{2}{c}{Under 25 (\%)} & \multicolumn{2}{c}{55+ (\%)} \\',
           r'\cmidrule(lr){2-3}\cmidrule(lr){4-5}\cmidrule(lr){6-7}\cmidrule(lr){8-9}\cmidrule(lr){10-11}',
           r'Industry & File & QCEW & File & ACS & File & ACS & File & ACS & File & ACS \\'], rows, r'>{\raggedright\arraybackslash}p{8.0cm}' + 'r' * 10,
          r'As Tables~\ref{tab:pay} and~\ref{tab:demog}. QCEW federal general government is one figure for defense and nondefense '
          r'and excludes the military.', long=True, size=r'\footnotesize', landscape=True)

    # key numbers for the text
    keys = {
        'people': f(fp.wt.sum() / 1e6), 'wage': f(g.get('wage', 0)), 'sec': f(g.get('se_c', 0)),
        'seo': f(g.get('se_other', 0)),
        'fcut': cuts(fcut), 'ccut': cuts(ccut),
        'top_prof_q5': f(F.loc['Professional and technical services'].eq_Q5),
        'food_q1': f(F.loc['Accommodation and food services'].eq_Q1),
    }
    write_main(keys)
    print('tables written', flush=True)


def write_main(k):
    doc = r'''\documentclass[11pt]{article}
\usepackage[margin=1in]{geometry}
\usepackage{booktabs,longtable,threeparttable,multirow,pdflscape,caption,array}
\usepackage[T1]{fontenc}
\usepackage{lmodern}
\usepackage[hidelinks]{hyperref}
\captionsetup{font=small,labelfont=bf,skip=4pt}
\setlength{\LTcapwidth}{\linewidth}
\renewcommand{\arraystretch}{1.08}
\title{The Industry Variable in the Tax Data: Summary Statistics, 2023}
\date{December 2026}
\author{}
\begin{document}
\maketitle

\section*{Overview}
Every adult (filer or spouse) with wages or self-employment income in the rebuild's 2023 tax file now has an industry:
one of BEA's 69 summary Input-Output industries with workers. That is ''' + k['people'] + r''' million people:
''' + k['wage'] + r''' million wage earners, ''' + k['sec'] + r''' million whose main work is self-employment with
Schedule C income, and ''' + k['seo'] + r''' million other mainly self-employed people (farm or partnership income).
Industries are drawn from the CPS ASEC by earnings, age, sex and marital status, then calibrated: wage earners to BEA's
employee counts and compensation by industry, and the mainly self-employed with Schedule C income to IRS Schedule C
returns and net income by sector (version 2 of the variable).

The tables show 2023, the latest year with every benchmark, grouped into 21 sectors; the appendix repeats them for all
69 industries. Table~\ref{tab:groups} gives the totals; Table~\ref{tab:people} the number of people by sector against
BEA, BLS, the ACS and the CPS; Tables~\ref{tab:earnq} and~\ref{tab:hhq} how each sector's workers spread across income
quintiles; Table~\ref{tab:pay} pay against QCEW and the ACS; Table~\ref{tab:demog} sex and age against the CPS; and
Table~\ref{tab:verif} the verification checks.

\paragraph{Income quintiles.} As in the earlier CPS analysis, each table shows the share of a sector's workers in each
income quintile (each row sums to 100; 20\% everywhere would mean no relationship). The tax file has no households, so
its quintiles use each person's own earnings (wages plus self-employment income), compared with the CPS on the same
measure. The earlier analysis used CPS household income; Table~\ref{tab:hhq} redoes it for 2023 for comparison. For
example, ''' + k['top_prof_q5'] + r'''\% of professional and technical services workers are in the top earnings quintile,
and ''' + k['food_q1'] + r'''\% of accommodation and food services workers in the bottom one.

\input{tables/t1_groups}
\input{tables/t2_people_sector}
\input{tables/t3_earn_quintiles}
\input{tables/t4_hh_quintiles}
\input{tables/t5_pay}
\input{tables/t6_demog}
\input{tables/t7_verification}

\clearpage
\appendix
\section*{Appendix: all 69 industries}
\input{tables/a1_people_code}
\clearpage
\input{tables/a2_quint_code}
\clearpage
\input{tables/a3_pay_demog_code}

\end{document}
'''
    open(os.path.join(HERE, 'industry_summary_2023.tex'), 'w').write(doc)


if __name__ == '__main__':
    main()
