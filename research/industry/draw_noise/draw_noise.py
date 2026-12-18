"""
How much of the 2023 industry statistics is noise from the random draw?

Each person's industry is one random draw from their calibrated probabilities (impute_industry.draw). This
script reruns the 2023 imputation (output redirected to rerun/, the real files are not touched), keeps each
person's probabilities Q, checks that the captured draw reproduces files/industry_2023.parquet, and then redraws
every person's industry R times with fresh random numbers. The spread across redraws is the draw noise.

For each sector it reports, for the statistics in the summary document (summary_doc/):
  share of people (Table 2), own-earnings quintile shares (Table 3), relative mean wage (Table 5), % women (Table 6)
  actual       value in the file as drawn
  expected     probability-weighted value (no draw noise; the mean over infinitely many redraws)
  sd           standard deviation across redraws
  gap          actual minus the benchmark used in the document (BEA, CPS, QCEW, ACS)
  gap_over_sd  |gap| / sd: above ~2 the gap is not draw noise
Also per BEA industry (69 codes): share of people, expected share, sd and an analytic sd
sqrt(sum w^2 q (1-q)) / total weight, as a cross-check of the simulation.

Not covered: noise from the CPS sample the probabilities are estimated from (see README notes in the answer).

Run (needs ~10 GB): sbatch run.sbatch
"""
import os
import sys

import numpy as np
import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
OUTPUT = os.path.join(HERE, '..')
sys.path.insert(0, os.path.join(OUTPUT, 'industry_imputation'))
sys.path.insert(0, os.path.join(OUTPUT, 'bea_check'))
sys.path.insert(0, os.path.join(OUTPUT, 'summary_doc'))
import impute_industry as imp  # noqa: E402
import make_summary_doc as md  # noqa: E402

YEAR = 2023
R = 200
SEED = 777
Q5 = md.Q

# ------------------------------------------------------------------ rerun the imputation, capturing Q
cap = {}
_read_tax, _draw = imp.read_tax, imp.draw


def read_tax_cap(year):
    tax, t = _read_tax(year)
    cap['tax'] = tax
    return tax, t


def draw_cap(Q, u):
    cap['Q'], cap['u'] = Q, u
    return _draw(Q, u)


def rerun():
    imp.OUT = os.path.join(HERE, 'rerun')
    os.makedirs(imp.OUT, exist_ok=True)
    imp.read_tax, imp.draw = read_tax_cap, draw_cap
    imp.main([YEAR])
    bea = pd.read_csv(imp.BEA_CSV, dtype={'bea_code': str})
    codes = np.array(bea[(bea.year == YEAR) & ~bea.bea_code.isin(['HS', '525'])].bea_code)
    return cap['tax'].reset_index(drop=True), cap['Q'], cap['u'], codes


# ------------------------------------------------------------------ statistics for one draw
class Stats:
    def __init__(self, tax, codes, rng):
        self.w = tax.wt.to_numpy()
        self.W = self.w.sum()
        self.wage = tax.wage.to_numpy()
        self.isw = self.wage > 0
        self.fem = 1 - tax.male.to_numpy()
        earn = (tax.wage + tax.se).to_numpy()
        self.q = np.searchsorted(Q5, md.quintiles(earn, self.w, rng)).astype(int)   # 0..4, fixed across draws
        self.sec_of_code = np.array([md.SECTOR_ORDER.index(md.CODE_SECTOR[c]) for c in codes])
        self.S = len(md.SECTOR_ORDER)
        self.K = len(codes)
        self.mean_all = np.average(self.wage[self.isw], weights=self.w[self.isw])

    def __call__(self, k):
        s, w, S = self.sec_of_code[k], self.w, self.S
        out = {'code_share': 100 * np.bincount(k, w, self.K) / self.W}
        n = np.bincount(s, w, S)
        out['share'] = 100 * n / self.W
        qs = np.bincount(s * 5 + self.q, w, S * 5).reshape(S, 5)
        out['quint'] = 100 * qs / qs.sum(1, keepdims=True)
        ww = w * self.isw
        out['relpay'] = np.bincount(s, ww * self.wage, S) / np.bincount(s, ww, S) / self.mean_all
        out['women'] = 100 * np.bincount(s, w * self.fem, S) / n
        return out

    def expected(self, Q):
        """Probability-weighted versions (ratios of expectations, which is what redraws average to)."""
        w, S = self.w, self.S
        M = np.zeros((self.K, S))
        M[np.arange(self.K), self.sec_of_code] = 1
        Qs = Q @ M                                            # person x sector probabilities
        n = w @ Qs
        quint = np.stack([(w * (self.q == j)) @ Qs for j in range(5)], 1)
        ww = w * self.isw
        return {'code_share': 100 * (w @ Q) / self.W, 'share': 100 * n / self.W,
                'quint': 100 * quint / quint.sum(1, keepdims=True),
                'relpay': ((ww * self.wage) @ Qs) / (ww @ Qs) / self.mean_all,
                'women': 100 * ((w * self.fem) @ Qs) / n}


# ------------------------------------------------------------------ benchmarks (as in the summary document)
def benchmarks(rng):
    emp = pd.read_csv(os.path.join(OUTPUT, 'industry_imputation', 'targets', 'bea_employees.csv'))
    emp = emp[emp.year == YEAR]
    bea = pd.Series(0.0, index=md.SECTOR_ORDER)
    for r in emp.itertuples():
        bea[md.CODE_SECTOR[r.codes.split('|')[0]]] += r.employees
    bea = 100 * bea / bea.sum()

    cp = md.cps_people()
    cp['sector'] = cp.industry.map(md.CODE_SECTOR)
    cp['eq'] = md.quintiles(cp.earn.to_numpy(), cp.wt.to_numpy(), rng)
    cq = cp.groupby(['sector', 'eq']).wt.sum().unstack().reindex(index=md.SECTOR_ORDER, columns=Q5)
    cq = 100 * cq.div(cq.sum(1), axis=0)

    qc = pd.read_csv(os.path.join(OUTPUT, 'verification2', 'check_qcew_pay_by_industry.csv'), dtype={'bea_code': str})
    qc = qc[qc.year == YEAR]
    qc['sector'] = qc.bea_code.replace({'GFG': 'GFGN'}).map(md.CODE_SECTOR)
    g = qc.groupby('sector')[['annual_avg_emplvl', 'total_annual_wages']].sum()
    qpay = (g.total_annual_wages / g.annual_avg_emplvl) / (g.total_annual_wages.sum() / g.annual_avg_emplvl.sum())

    d = pd.read_csv(os.path.join(OUTPUT, 'verification3', 'check_demographics_by_industry.csv'), dtype={'bea_code': str})
    d = d[(d.year == YEAR) & (d.benchmark == 'acs')]
    d['sector'] = d.bea_code.map(md.CODE_SECTOR)
    d['wf'] = d.women_pct_acs * d.worker_share_pct_acs
    g2 = d.groupby('sector')[['wf', 'worker_share_pct_acs']].sum()
    women = g2.wf / g2.worker_share_pct_acs
    return {'share': bea.to_numpy(), 'quint': cq.to_numpy(), 'relpay': qpay.reindex(md.SECTOR_ORDER).to_numpy(),
            'women': women.reindex(md.SECTOR_ORDER).to_numpy()}, {'share': 'BEA 6.4D employees', 'quint': 'CPS own earnings',
                                                                   'relpay': 'QCEW', 'women': 'ACS 2023'}


# ------------------------------------------------------------------ main
def main():
    tax, Q, u, codes = rerun()
    side = pd.read_parquet(os.path.join(OUTPUT, 'industry_imputation', 'files', f'industry_{YEAR}.parquet'))
    k0 = _draw(Q, u)
    m = tax[['id', 'person']].assign(code=codes[k0]).merge(
        side.melt('id', ['industry1', 'industry2'], 'col', 'saved').assign(person=lambda x: x.col.str[-1].astype(int)),
        on=['id', 'person'], how='left')
    same = (m.code == m.saved).mean()
    print(f'captured draw reproduces the saved file for {100 * same:.4f}% of {len(m):,} people', flush=True)

    rng = np.random.default_rng(SEED)
    st = Stats(tax, codes, rng)
    act, exp = st(k0), st.expected(Q)
    C = np.cumsum(Q, axis=1)
    C[:, -1] = 1.0
    sims = {key: [] for key in act}
    for r in range(R):
        k = (rng.random(len(Q))[:, None] > C).sum(axis=1)
        o = st(k)
        for key in sims:
            sims[key].append(o[key])
        if r % 50 == 0:
            print(f'  redraw {r}', flush=True)
    sd = {key: np.std(np.array(v), axis=0, ddof=1) for key, v in sims.items()}

    bench, bname = benchmarks(rng)
    rows = []
    for key, label in (('share', 'Share of people (%)'), ('relpay', 'Relative mean wage'), ('women', 'Women (%)')):
        for i, s in enumerate(md.SECTOR_ORDER):
            rows.append({'measure': label, 'sector': s, 'quintile': '', 'actual': act[key][i], 'expected': exp[key][i],
                         'sd': sd[key][i], 'benchmark': bname[key], 'benchmark_value': bench[key][i]})
    for i, s in enumerate(md.SECTOR_ORDER):
        for j, q in enumerate(Q5):
            rows.append({'measure': 'Own-earnings quintile share (%)', 'sector': s, 'quintile': q,
                         'actual': act['quint'][i, j], 'expected': exp['quint'][i, j], 'sd': sd['quint'][i, j],
                         'benchmark': bname['quint'], 'benchmark_value': bench['quint'][i, j]})
    t = pd.DataFrame(rows)
    t['actual_minus_expected'] = t.actual - t.expected
    t['gap'] = t.actual - t.benchmark_value
    t['gap_over_sd'] = t.gap.abs() / t.sd
    t.to_csv(os.path.join(HERE, 'draw_noise_by_sector.csv'), index=False, float_format='%.6g')

    w = tax.wt.to_numpy()
    an = 100 * np.sqrt((w ** 2) @ (Q * (1 - Q))) / w.sum()
    c = pd.DataFrame({'bea_code': codes, 'actual_share': act['code_share'], 'expected_share': exp['code_share'],
                      'sd_sim': sd['code_share'], 'sd_analytic': an})
    c['sd_pct_of_share'] = 100 * c.sd_sim / c.expected_share
    c['records'] = np.bincount(k0, minlength=len(codes))
    c.to_csv(os.path.join(HERE, 'draw_noise_by_industry.csv'), index=False, float_format='%.6g')

    summ = t.groupby('measure').agg(median_sd=('sd', 'median'), max_sd=('sd', 'max'),
                                    median_abs_gap=('gap', lambda x: x.abs().median()),
                                    share_gaps_over_2sd=('gap_over_sd', lambda x: (x > 2).mean()))
    summ.to_csv(os.path.join(HERE, 'draw_noise_summary.csv'), float_format='%.6g')
    pd.set_option('display.width', 220)
    print(summ.round(3).to_string())
    print(c.sort_values('sd_pct_of_share', ascending=False).head(12).round(4).to_string(index=False))
    print(c[['sd_sim', 'sd_analytic']].describe().round(4).to_string())
    print(t[t.measure != 'Own-earnings quintile share (%)'].round(3).to_string(index=False))
    print(t[t.measure == 'Own-earnings quintile share (%)'].sort_values('sd', ascending=False).head(15).round(2).to_string(index=False))


if __name__ == '__main__':
    main()
