"""
Add-on step: give every worker in the rebuild's Tax-Simulator files an industry
(BEA summary Input-Output industry, 71 codes) drawn from the CPS ASEC and
calibrated so wages by industry match BEA's compensation-of-employees shares.

Inputs
  tax files   <final>/<year>/taxsim/y<year>/tax_units_<year>.parquet  (read only)
  CPS ASEC    shared cps_asec_common_v2 extract, survey years 2015-2026
              (income years 2014-2025)
  BEA         output/bea_check/bea_summary_2014_2023.csv: compensation of employees by
              summary industry (Use table before redefinitions; same codes as the Make table)
  crosswalk   output/bea_check/cps_vs_bea.py: bea_crosswalk(Census INDLY, CLASSWLY)

Who gets an industry: each adult (primary filer = 1, spouse = 2) with wages > 0
or self-employment income (Schedule C + farm + partnership SE earnings) != 0.
Everyone else gets a blank. CPS donors: ASEC workers last year with an industry
(WORKLY 2, INDLY > 0) and wages > 0 or INCBUS + INCFARM != 0.

Method, per tax year Y
 1. CPS pool: income years Y-1..Y+1 that exist (2014-2025); for Y > 2024, 2023-2025.
 2. Cells, built the same way in the CPS and the tax file:
      earner type   wage only / wage + SE / SE only
      income band   wage deciles (weighted, ranked within each source and year, so
                    CPS underreporting does not shift bands); SE-only: SE loss or
                    SE terciles
      age band      <25, 25-34, 35-44, 45-54, 55-64, 65+
      sex, married  (tax: filing status joint or separate; CPS: MARST 1-2)
    A cell with fewer than MIN_CELL CPS cases falls back, in order, to the cell
    without married, then without sex, then with 3 age bands, then type x band.
 3. P(industry | cell) = weighted CPS shares.
 4. tips_lh = 1 (the file's flag that tips come mostly from leisure and
    hospitality) restricts the person to BEA 711AS, 713, 721, 722.
 5. Calibration (wage earners only): industry factors f_k, P'(k|cell) ~ P(k|cell) f_k,
    iterated until expected weighted wages by industry match BEA compensation shares
    for year min(Y, 2023). BEA's Housing (HS) and Funds/trusts (525) have no CPS
    workers and are dropped from the targets (0.2% of compensation).
    SE-only people keep the uncalibrated CPS mix (BEA compensation excludes them).
 6. Draw: one uniform per person from a hash of (year, id, person), so the draw is
    keyed by record id and reproducible.

Outputs (output/industry_imputation/files/)
  industry_<year>.parquet       id, industry1, industry2 (BEA code; null = no work income)
  checks/check_<year>.csv       per BEA industry: target, file wage share before and
                                after calibration, CPS wage share, worker shares
  checks/summary.csv            one row per year

Run: module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
     python3 -P -s impute_industry.py [years...]      (default 2015-2075; about 6 minutes and 3 GB per year)
     or all years as a Slurm array: sbatch run_years.sbatch
"""
import csv
import os
import sys

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, '..', 'bea_check'))
from cps_vs_bea import bea_crosswalk  # noqa: E402

FINAL = '/nfs/roberts/scratch/pi_nrs36/jar335/rebuild/explore/2026-12-01/fullrun/run/final'
CPS_ROOT = '/nfs/roberts/project/pi_nrs36/shared/raw_data/CPS-ASEC/cps_asec_common_v2'
BEA_CSV = os.path.join(HERE, '..', 'bea_check', 'bea_summary_2014_2023.csv')
OUT = os.path.join(HERE, 'files')
CPS_INCOME_YEARS = range(2014, 2026)
BEA_LAST = 2023
MIN_CELL = 50
LH = ['711AS', '713', '721', '722']
SEED = 20261202
CPS_VARS = ['YEAR', 'ASECFLAG', 'ASECWT', 'AGE', 'SEX', 'MARST', 'WORKLY', 'INDLY', 'CLASSWLY',
            'INCWAGE', 'INCBUS', 'INCFARM']
TAX_COLS = ['id', 'weight', 'filing_status', 'male1', 'male2', 'age1', 'age2', 'wages1', 'wages2',
            'sole_prop1', 'sole_prop2', 'farm1', 'farm2', 'part_se1', 'part_se2', 'tips_lh1', 'tips_lh2']
AGE_EDGES = [-1, 24, 34, 44, 54, 64, 200]
AGE3 = {0: 0, 1: 1, 2: 1, 3: 1, 4: 2, 5: 2}


# ---------------------------------------------------------------- CPS
def read_cps(income_year):
    y = income_year + 1
    d = f'{CPS_ROOT}/cps{y}_03s'
    spec = {r['var_name']: r for r in csv.DictReader(open(f'{d}/variables.csv'))}
    cols = [(int(spec[v]['start']) - 1, int(spec[v]['end'])) for v in CPS_VARS]
    df = pd.read_fwf(f'{d}/cps_{y}_03s.dat.gz', colspecs=cols, names=CPS_VARS, header=None,
                     compression='gzip', dtype='float64')
    for v in CPS_VARS:
        k = int(spec[v]['imp_decim'] or 0)
        if k:
            df[v] = df[v] / 10 ** k
    for v in ['INCWAGE', 'INCBUS', 'INCFARM']:
        df.loc[df[v] >= 99999998, v] = 0
    df['wage'] = df.INCWAGE
    df['se'] = df.INCBUS + df.INCFARM
    df = df[(df.ASECFLAG == 1) & (df.WORKLY == 2) & (df.INDLY > 0) & (df.ASECWT > 0)
            & ((df.wage > 0) | (df.se != 0))].copy()
    df['industry'] = [bea_crosswalk(int(i), int(c)) for i, c in zip(df.INDLY, df.CLASSWLY)]
    p = pd.DataFrame({'wt': df.ASECWT, 'wage': df.wage, 'se': df.se, 'age': df.AGE,
                      'male': (df.SEX == 1).astype(int), 'married': df.MARST.isin([1, 2]).astype(int),
                      'industry': df.industry, 'income_year': income_year})
    return add_cells(p)


# ---------------------------------------------------------------- cells
def wquantile_rank(x, w):
    """Weighted mid-rank in [0, 1] of each x."""
    o = np.argsort(x, kind='stable')
    cw = np.cumsum(w[o]) - 0.5 * w[o]
    r = np.empty(len(x))
    r[o] = cw / w.sum()
    return r


def add_cells(p):
    """Adds etype, band, ageb to a person frame with wt, wage, se, age, male, married (one source-year)."""
    p = p.copy()
    haw, hse = p.wage > 0, p.se != 0
    p['etype'] = np.select([haw & ~hse, haw & hse], [0, 1], 2)
    p['band'] = -1
    m = haw.to_numpy()
    p.loc[m, 'band'] = np.minimum((wquantile_rank(p.wage.to_numpy()[m], p.wt.to_numpy()[m]) * 10).astype(int), 9)
    s = (~haw).to_numpy()
    neg = s & (p.se < 0).to_numpy()
    pos = s & (p.se > 0).to_numpy()
    p.loc[neg, 'band'] = 0
    if pos.any():
        p.loc[pos, 'band'] = 1 + np.minimum((wquantile_rank(p.se.to_numpy()[pos], p.wt.to_numpy()[pos]) * 3).astype(int), 2)
    p['ageb'] = pd.cut(p.age, AGE_EDGES, labels=False).astype(int)
    p['age3'] = p.ageb.map(AGE3)
    return p


LEVELS = [['etype', 'band', 'ageb', 'male', 'married'],
          ['etype', 'band', 'ageb', 'male'],
          ['etype', 'band', 'ageb'],
          ['etype', 'band', 'age3'],
          ['etype', 'band']]


def cell_probs(cps, codes):
    """For each level, a table key -> (n, probability vector over codes)."""
    tabs = []
    for keys in LEVELS:
        g = cps.pivot_table(index=keys, columns='industry', values='wt', aggfunc='sum', fill_value=0)
        g = g.reindex(columns=codes, fill_value=0)
        n = cps.groupby(keys).size().reindex(g.index)
        tabs.append((keys, g.div(g.sum(axis=1), axis=0), n))
    return tabs


def person_probs(tax, tabs, codes):
    """Probability matrix (persons x codes) from the most detailed cell with >= MIN_CELL CPS cases."""
    P = np.full((len(tax), len(codes)), np.nan)
    level = np.full(len(tax), -1)
    todo = np.ones(len(tax), bool)
    for li, (keys, prob, n) in enumerate(tabs):
        ok = prob[(n >= MIN_CELL).to_numpy()] if li < len(tabs) - 1 else prob
        idx = pd.MultiIndex.from_frame(tax.loc[todo, keys]) if len(keys) > 1 else pd.Index(tax.loc[todo, keys[0]])
        pos = ok.index.get_indexer(idx)
        hit = pos >= 0
        rows = np.flatnonzero(todo)[hit]
        P[rows] = ok.to_numpy()[pos[hit]]
        level[rows] = li
        todo[rows] = False
        if not todo.any():
            break
    assert not todo.any(), f'{todo.sum()} persons with no CPS cell'
    return P, level


# ---------------------------------------------------------------- tax file
def read_tax(year):
    path = f'{FINAL}/{year}/taxsim/y{year}/tax_units_{year}.parquet'
    t = pq.read_table(path, columns=TAX_COLS).to_pandas()
    assert t.id.is_unique
    t = t[t.weight > 0]
    married = t.filing_status.isin([2, 3]).astype(int)
    out = []
    for k in (1, 2):
        se = t[f'sole_prop{k}'].fillna(0) + t[f'farm{k}'].fillna(0) + t[f'part_se{k}'].fillna(0)
        p = pd.DataFrame({'id': t.id, 'person': k, 'wt': t.weight, 'wage': t[f'wages{k}'].fillna(0), 'se': se,
                          'sp': t[f'sole_prop{k}'].fillna(0),
                          'age': t[f'age{k}'], 'male': t[f'male{k}'], 'married': married,
                          'tips_lh': t[f'tips_lh{k}'].fillna(0)})
        p = p[(p.wage > 0) | (p.se != 0)]
        if k == 2:
            # a few joint returns have no spouse age or sex (the converter's notes): use the filer's age and the
            # opposite sex for the cell only
            miss = p.age.isna() | p.male.isna()
            read_tax.spouse_filled = int(miss.sum())
            p.loc[miss, 'age'] = t.loc[p.index[miss], 'age1']
            p.loc[miss, 'male'] = 1 - t.loc[p.index[miss], 'male1']
        assert p.age.notna().all() and p.male.notna().all(), f'person {k}: missing age or sex on a worker'
        p['male'] = p.male.astype(int)
        out.append(p)
    return add_cells(pd.concat(out, ignore_index=True)), t


# ---------------------------------------------------------------- calibration and draw
def calibrate_two(P, w, v, cgroup, vgroup, ct, vt, tol=1e-6):
    """Two-target calibration (maximum entropy). Q_ik ~ P_ik exp(a_g(k) + b_h(k) * v_i), with a and b chosen so that
         sum_i w_i Q_ik summed over each count group g  = ct_g  (shares of sum_i w_i)
         sum_i w_i v_i Q_ik summed over each value group h = vt_h (shares of sum_i w_i v_i)
    P: persons x codes (rows sum to 1, zeros allowed); cgroup, vgroup: group index of each code.
    Solved by minimizing the convex dual with L-BFGS. Returns Q, the largest moment error, and the solver result."""
    from scipy.optimize import minimize
    from scipy.special import logsumexp
    wn = w / w.sum()
    vs = v / np.dot(wn, v)
    with np.errstate(divide='ignore'):
        logP = np.log(P)
    nc, nv = int(cgroup.max()) + 1, int(vgroup.max()) + 1

    def scores(theta):
        a, b = theta[:nc], theta[nc:]
        return logP + a[cgroup][None, :] + vs[:, None] * b[vgroup][None, :]

    def fg(theta):
        S = scores(theta)
        lse = logsumexp(S, axis=1)
        Q = np.exp(S - lse[:, None])
        mc = np.bincount(cgroup, weights=wn @ Q, minlength=nc)
        mv = np.bincount(vgroup, weights=(wn * vs) @ Q, minlength=nv)
        f = np.dot(wn, lse) - np.dot(theta[:nc], ct) - np.dot(theta[nc:], vt)
        return f, np.concatenate([mc - ct, mv - vt])

    res = minimize(fg, np.zeros(nc + nv), jac=True, method='L-BFGS-B',
                   options={'maxiter': 20000, 'maxfun': 40000, 'gtol': 1e-12, 'ftol': 1e-15, 'maxcor': 30})
    S = scores(res.x)
    Q = np.exp(S - logsumexp(S, axis=1)[:, None])
    err = np.abs(fg(res.x)[1]).max()
    return Q, err, res


def held_targets(P, w, v, groups_held, cgroup, vgroup, nc, nv):
    """Shares that held groups keep: their expected count and value shares under P."""
    wn = w / w.sum()
    vs = v / np.dot(wn, v)
    mc = np.bincount(cgroup, weights=wn @ P, minlength=nc)
    mv = np.bincount(vgroup, weights=(wn * vs) @ P, minlength=nv)
    return mc, mv


def restrict_lh(P, tips_lh, codes, lh_fallback):
    lh = np.isin(codes, LH)
    P = P.copy()
    r = tips_lh == 1
    P[np.ix_(r, ~lh)] = 0
    empty = r & (P.sum(axis=1) == 0)
    P[empty] = lh_fallback
    P[r] /= P[r].sum(axis=1, keepdims=True)
    return P, r


def splitmix_uniform(year, ids, person):
    x = (np.uint64(SEED) * np.uint64(1000003) + np.uint64(year)) ^ (ids.astype(np.uint64) * np.uint64(2) + person.astype(np.uint64))
    with np.errstate(over='ignore'):
        x = x + np.uint64(0x9E3779B97F4A7C15)
        x = (x ^ (x >> np.uint64(30))) * np.uint64(0xBF58476D1CE4E5B9)
        x = (x ^ (x >> np.uint64(27))) * np.uint64(0x94D049BB133111EB)
        x = x ^ (x >> np.uint64(31))
    return (x >> np.uint64(11)).astype(np.float64) / float(1 << 53)


def draw(Q, u):
    c = np.cumsum(Q, axis=1)
    c[:, -1] = 1.0
    return (u[:, None] > c).sum(axis=1)


# ---------------------------------------------------------------- targets
EMP_CSV = os.path.join(HERE, 'targets', 'bea_employees.csv')
SOI_CSV = os.path.join(HERE, 'targets', 'soi_schedule_c.csv')
SOI_LAST = 2023
GOV = ['GFGD', 'GFGN', 'GFE', 'GSLG', 'GSLE']


def wage_targets(codes, comp, emp):
    """Count groups (BEA 6.4D lines) and value groups (one per code) for wage earners, with target shares."""
    pos = {c: i for i, c in enumerate(codes)}
    cg = np.full(len(codes), -1)
    ct, labels = [], []
    for r in emp.itertuples():
        mine = [c for c in r.codes.split('|') if c in pos]
        if not mine:
            continue                       # 525 funds and trusts: no CPS workers
        for c in mine:
            cg[pos[c]] = len(ct)
        ct.append(r.employees)
        labels.append(r.nipa_name)
    assert (cg >= 0).all(), [c for c in codes if cg[pos[c]] < 0]
    ct = np.array(ct) / np.sum(ct)
    vg = np.arange(len(codes))
    vt = comp / comp.sum()
    return cg, ct, vg, vt, labels


def se_targets(codes, soi, P, w, v):
    """Count and value groups for the mainly self-employed with Schedule C: SOI's 18 sectors, plus farms (111CA) and
    government held at their CPS shares (SOI's table is nonfarm and has no government)."""
    pos = {c: i for i, c in enumerate(codes)}
    g = np.full(len(codes), -1)
    labels = []
    for r in soi.itertuples():
        for c in r.codes.split('|'):
            if c in pos:
                g[pos[c]] = len(labels)
        labels.append(r.soi_sector)
    n_soi = len(labels)
    for name, cs in (('Farms (held at CPS share)', ['111CA']), ('Government (held at CPS share)', GOV)):
        for c in cs:
            g[pos[c]] = len(labels)
        labels.append(name)
    assert (g >= 0).all(), [c for c in codes if g[pos[c]] < 0]
    mc, mv = held_targets(P, w, v, None, g, g, len(labels), len(labels))
    held_c, held_v = mc[n_soi:].sum(), mv[n_soi:].sum()
    ret = soi.returns.to_numpy()
    inc = soi.net_income.to_numpy()
    ct = np.concatenate([(1 - held_c) * ret / ret.sum(), mc[n_soi:]])
    vt = np.concatenate([(1 - held_v) * inc / inc.sum(), mv[n_soi:]])
    return g, ct, g, vt, labels


# ---------------------------------------------------------------- main
def main(years):
    os.makedirs(os.path.join(OUT, 'checks'), exist_ok=True)
    bea = pd.read_csv(BEA_CSV, dtype={'bea_code': str})
    emp_all = pd.read_csv(EMP_CSV)
    soi_all = pd.read_csv(SOI_CSV)
    cps_all = {}
    summary = []
    for year in years:
        pool = [y for y in (year - 1, year, year + 1) if y in CPS_INCOME_YEARS] if year <= 2024 else [2023, 2024, 2025]
        for y in pool:
            if y not in cps_all:
                cps_all[y] = read_cps(y)
                print(f'  read CPS income year {y}: {len(cps_all[y]):,} workers', flush=True)
        cps = pd.concat([cps_all[y] for y in pool], ignore_index=True)
        cps['wt'] = cps.wt / len(pool)
        by = min(year, BEA_LAST)
        b = bea[(bea.year == by) & ~bea.bea_code.isin(['HS', '525'])].set_index('bea_code')
        codes = np.array(b.index)
        assert set(cps.industry) <= set(codes), set(cps.industry) - set(codes)

        tax, t = read_tax(year)
        tabs = cell_probs(cps, codes)
        P0, level = person_probs(tax, tabs, codes)
        lh_fallback = cps[cps.industry.isin(LH)].groupby('industry').wt.sum().reindex(codes, fill_value=0).to_numpy()
        lh_fallback = lh_fallback / lh_fallback.sum()
        P0, lh_mask = restrict_lh(P0, tax.tips_lh.to_numpy(), codes, lh_fallback)

        # who is calibrated to what
        semain = ((tax.wage <= 0) | (tax.se > tax.wage)).to_numpy()
        gw = (tax.wage > 0).to_numpy() & ~semain           # wage earners: BEA employees + BEA compensation
        gs = semain & (tax.sp != 0).to_numpy()             # mainly self-employed with Schedule C: SOI
        Q = P0.copy()
        wt = tax.wt.to_numpy()

        cg, ct, vg, vt, emp_labels = wage_targets(codes, b.comp_employees_musd.to_numpy(), emp_all[emp_all.year == by])
        Qw, err_w, res_w = calibrate_two(P0[gw], wt[gw], tax.wage.to_numpy()[gw], cg, vg, ct, vt)
        Q[gw] = Qw
        soi = soi_all[soi_all.year == min(year, SOI_LAST)].reset_index(drop=True)
        sg, sct, svg, svt, soi_labels = se_targets(codes, soi, P0[gs], wt[gs], tax.sp.to_numpy()[gs])
        Qs, err_s, res_s = calibrate_two(P0[gs], wt[gs], tax.sp.to_numpy()[gs], sg, svg, sct, svt)
        Q[gs] = Qs

        u = splitmix_uniform(year, tax.id.to_numpy(), tax.person.to_numpy())
        k = draw(Q, u)
        tax['industry'] = codes[k]
        tax['group'] = np.select([gw, gs], ['wage', 'se_schedule_c'], 'se_other')

        # side file
        side = pd.DataFrame({'id': t.id.to_numpy()})
        for p in (1, 2):
            m = tax[tax.person == p].set_index('id').industry
            side[f'industry{p}'] = side.id.map(m)
        pq.write_table(pa.Table.from_pandas(side, preserve_index=False), os.path.join(OUT, f'industry_{year}.parquet'))

        # checks: wage earners by BEA code, and the self-employed by SOI sector
        def gshare(idx, w, grp, n):
            return 100 * np.bincount(grp[idx], weights=w, minlength=n) / w.sum()
        kw, ks = k[gw], k[gs]
        wage_w = tax.wage.to_numpy()[gw]
        chk = pd.DataFrame({
            'bea_code': codes, 'bea_name': b.bea_name.to_numpy(),
            'bea_comp_share_pct': 100 * vt,
            'file_wage_share_uncalibrated_pct': 100 * ((wt[gw] * wage_w) @ P0[gw]) / (wt[gw] * wage_w).sum(),
            'file_wage_share_drawn_pct': gshare(kw, wt[gw] * wage_w, np.arange(len(codes)), len(codes)),
            'file_worker_share_drawn_pct': gshare(kw, wt[gw], np.arange(len(codes)), len(codes)),
            'bea_employee_group': [emp_labels[g] for g in cg],
        })
        chk.to_csv(os.path.join(OUT, 'checks', f'check_wage_{year}.csv'), index=False, float_format='%.6g')
        empc = pd.DataFrame({'bea_6_4d_line': emp_labels, 'bea_employee_share_pct': 100 * ct,
                             'file_worker_share_uncalibrated_pct': 100 * np.bincount(cg, weights=wt[gw] @ P0[gw], minlength=len(ct)) / wt[gw].sum(),
                             'file_worker_share_drawn_pct': gshare(cg[kw], wt[gw], np.arange(len(ct)), len(ct))})
        empc.to_csv(os.path.join(OUT, 'checks', f'check_employees_{year}.csv'), index=False, float_format='%.6g')
        sp_s = tax.sp.to_numpy()[gs]
        sec = pd.DataFrame({'sector': soi_labels, 'target_returns_share_pct': 100 * sct,
                            'file_people_share_uncalibrated_pct': 100 * np.bincount(sg, weights=wt[gs] @ P0[gs], minlength=len(sct)) / wt[gs].sum(),
                            'file_people_share_drawn_pct': gshare(sg[ks], wt[gs], np.arange(len(sct)), len(sct)),
                            'target_net_income_share_pct': 100 * svt,
                            'file_income_share_uncalibrated_pct': 100 * np.bincount(sg, weights=(wt[gs] * sp_s) @ P0[gs], minlength=len(sct)) / (wt[gs] * sp_s).sum(),
                            'file_income_share_drawn_pct': gshare(sg[ks], wt[gs] * sp_s, np.arange(len(sct)), len(sct))})
        sec.to_csv(os.path.join(OUT, 'checks', f'check_schedule_c_{year}.csv'), index=False, float_format='%.6g')

        dis = lambda a, c: 0.5 * np.abs(np.asarray(a) - np.asarray(c)).sum()
        summary.append({
            'tax_year': year, 'cps_income_years': f'{pool[0]}-{pool[-1]}', 'bea_year': by, 'soi_year': min(year, SOI_LAST),
            'persons_with_industry': len(tax), 'weighted_persons_millions': wt.sum() / 1e6,
            'wage_group_millions': wt[gw].sum() / 1e6, 'se_schedule_c_group_millions': wt[gs].sum() / 1e6,
            'se_other_group_millions': wt[~gw & ~gs].sum() / 1e6,
            'cells_full_detail_pct': 100 * np.average(level == 0, weights=wt),
            'wage_solver_ok': bool(res_w.success), 'wage_max_moment_error': err_w, 'wage_solver_iterations': res_w.nit,
            'se_solver_ok': bool(res_s.success), 'se_max_moment_error': err_s, 'se_solver_iterations': res_s.nit,
            'wage_share_gap_uncal_vs_bea_comp': dis(chk.file_wage_share_uncalibrated_pct, chk.bea_comp_share_pct),
            'wage_share_gap_drawn_vs_bea_comp': dis(chk.file_wage_share_drawn_pct, chk.bea_comp_share_pct),
            'worker_share_gap_uncal_vs_bea_employees': dis(empc.file_worker_share_uncalibrated_pct, empc.bea_employee_share_pct),
            'worker_share_gap_drawn_vs_bea_employees': dis(empc.file_worker_share_drawn_pct, empc.bea_employee_share_pct),
            'se_people_gap_uncal_vs_soi': dis(sec.file_people_share_uncalibrated_pct, sec.target_returns_share_pct),
            'se_people_gap_drawn_vs_soi': dis(sec.file_people_share_drawn_pct, sec.target_returns_share_pct),
            'se_income_gap_uncal_vs_soi': dis(sec.file_income_share_uncalibrated_pct, sec.target_net_income_share_pct),
            'se_income_gap_drawn_vs_soi': dis(sec.file_income_share_drawn_pct, sec.target_net_income_share_pct),
            'tips_lh_outside_LH': int((tax.tips_lh.eq(1) & ~tax.industry.isin(LH)).sum()),
            'spouses_missing_age_sex_filled': read_tax.spouse_filled,
        })
        r = summary[-1]
        print(f"{year}: wage solver {'ok' if r['wage_solver_ok'] else 'NOT CONVERGED'} (err {err_w:.1e}), "
              f"SE solver {'ok' if r['se_solver_ok'] else 'NOT CONVERGED'} (err {err_s:.1e}); "
              f"wages vs BEA {r['wage_share_gap_uncal_vs_bea_comp']:.1f}->{r['wage_share_gap_drawn_vs_bea_comp']:.2f}, "
              f"workers vs BEA {r['worker_share_gap_uncal_vs_bea_employees']:.1f}->{r['worker_share_gap_drawn_vs_bea_employees']:.2f}, "
              f"SE people vs SOI {r['se_people_gap_uncal_vs_soi']:.1f}->{r['se_people_gap_drawn_vs_soi']:.2f}, "
              f"SE income vs SOI {r['se_income_gap_uncal_vs_soi']:.1f}->{r['se_income_gap_drawn_vs_soi']:.2f}", flush=True)
        pd.DataFrame([r]).to_csv(os.path.join(OUT, 'checks', f'summary_{year}.csv'), index=False, float_format='%.6g')
    combine_summaries()


def combine_summaries():
    """checks/summary.csv from the per-year summary files (years run as separate Slurm tasks write their own)."""
    d = os.path.join(OUT, 'checks')
    parts = [pd.read_csv(os.path.join(d, f)) for f in sorted(os.listdir(d)) if f.startswith('summary_') and f.endswith('.csv')]
    pd.concat(parts).sort_values('tax_year').to_csv(os.path.join(d, 'summary.csv'), index=False, float_format='%.6g')


if __name__ == '__main__':
    yrs = [int(a) for a in sys.argv[1:]] or list(range(2015, 2076))
    main(yrs)
