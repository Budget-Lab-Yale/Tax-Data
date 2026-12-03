"""Survey items translated by stated reporting forms, during training (train.py).

Some survey units report an amount that differs from what their tax return would show; most often a holder reports
zero. For each survey item with a reporting form (settings "translation", reporting_form), the item's slot on the
survey's rows holds the amount on the tax data's definition, which is never observed and is drawn during training. What
the survey reported is kept aside and enters only through the form. At the start of each pass from fill_from_pass on,
refit does three things for every survey and item:

1. The tax side. For each survey record, the distribution of the item among tax-data units with the record's
   taken-as-right variables (z0: married, dependents, age range, wages). Every question of the tax side is asked of an
   averaged copy of the network (train.py): it equals the network at the end of the pass before the forms start, and
   after each later pass every weight of the copy becomes 0.9 x its old value + 0.1 x the trained network's, so a pass
   k passes back counts 0.1 x 0.9^k (10% the last pass, 3.5% ten passes back). The trained network's own answers move
   by several points from pass to pass; the copy's move less. W comes from the trained network. The tax data is the PUF's filers plus the
   CPS's non-filers, whose amounts are taken as true:
   - filers: the network under the PUF's label. The AGI group label is always shown on PUF records, so this is a mix
     over the 12 groups: each group's share of 2015 returns times the network's chance, within the group, of the
     record's z0 (and any other amounts it is given), one slot at a time;
   - non-filers: the network under the CPS's label at the CPS year nearest the survey year, with the filing flag 0. A
     CPS row whose filing flag is 0 in a pass carries its answers as reported in that pass and is never drawn, so this
     answer is learned from the CPS's own answers, not from the method's draws. An item the CPS does not measure is
     zero for every non-filer, as in the tax data; a presence flag the CPS rows do not carry but whose parts they do
     (the CEX's Schedules C and F flag) is 1 unless every part is zero, from the network's chances of the parts;
   - the two are mixed in proportion to the tax data's expected units of each kind like the record: F x P_PUF(z0) for
     filers and N x P_CPS(z0 | not filing) for non-filers, where F and N are the tax data's filers and non-filers in the
     survey year (tax_data_<year>.parquet) and the chances come from the network. Example, 2019: F = 148.5 million,
     N = 21.5 million; if P_PUF(z0) = 0.4% and P_CPS(z0 | not filing) = 0.1%, the filers' share is
     594,000 / (594,000 + 21,500) = 96.5%.
   A CPS row is a filer or a non-filer by its filing flag in the pass. Its tax side is the filers' alone: a CPS row
   with the flag 1 is drawn against the PUF; one with the flag 0 is not drawn.
2. The fit. The form's parameters are chosen to maximize the exact likelihood of what the survey records answered,
   given the tax side given z0 alone: for each record, the sum over the item's bands of (the tax side's chance of the
   band) x (the form's chance that a holder of that band gives the record's answer), logged and weighted by survey
   weight. CPS rows enter only while their filing flag is 1.
3. The draw. Each record's amount is drawn from (the tax side given z0 and the record's current amounts of the other
   items with a form) x (the form's chance of the record's answer) x W (how much more likely the record's survey-only
   items are at that amount than for a typical record like it, from the network under the survey's label). Items are
   drawn in turn, each given the current draws of the others. Totals that the survey carries and that have a drawn
   part (on the CPS: dividends, Schedules C and F, business income) are computed again from their parts after each
   draw, and are hidden when W is computed for one of their parts. Where the item with a form is itself a total whose
   parts the survey carries (on the CPS: taxable pensions plus taxable IRA distributions), the part that holds the
   survey's answer (taxable pensions) is cut again from the drawn total, and hidden when W is computed for the total.
   Each batch of the pass trains on the draws.

The form (FRAMEWORK.md, section 5): term 1, the chance a holder of d dollars reports any amount,
logistic(a + c1 x ln|d| + shifts by age range and wages + delta x [d is a loss]); term 2, a reporter reports k x d (k
fixed, or fit over a grid). A yes-or-no item (a presence row: the SCF's partnership flag, the CEX's Schedules C and F
flag) has the form without the dollar term: a holder answers yes with chance logistic(a + the shifts), a unit with
none answers no. The loss shift delta is on every item whose amount can be a loss (an item with loss bands):
it lets a loss holder report at a different rate from a gain holder of the same size. Example: with a = -4, c1 = 0.6 and
delta = -3, a holder of a $5,000 gain reports with chance logistic(-4 + 0.6 x 8.52) = 75%, and a holder of a $5,000 loss
with chance logistic(-4 + 0.6 x 8.52 - 3) = 13%. A unit with none reports none. A row matched against another variable
by function 1 (the CPS's dividends) takes the tax side of its own slot.

A record whose answer the survey withheld (the SCF's code -9: a loss of unknown size; the amount is missing) has the
withheld-answer form (FRAMEWORK.md, section 5, term 4, a known code with no parameters): the chance of the answer
"withheld" is the same for every loss band and zero for every other band. Its amount is drawn each pass from the tax
side given z0 and the other items, times that form, times W, so it is always a loss; the network trains on the draw. It
is left out of the fit: with no parameter its term in the likelihood is the same whatever the parameters are.

Writes to the model folder: fill_log.csv (the draws, each pass), form_fits.csv (the fitted parameters, each pass),
tax_side_log.csv, and at the last pass posterior_<survey>_<item>.parquet and chances_<survey>_<item>.pt (each drawn
record's chances). The method is in
/nfs/roberts/scratch/pi_nrs36/jar335/rebuild/explore/2026-11-16/translation_framework/FRAMEWORK.md.

Not built: other shared items taken as right in the tax side's conditions (only z0 and the items with a form), and
survey years whose dollars differ from the PUF year's (the curve reads each band's amount in PUF-year dollars).
"""
from contextlib import nullcontext
import math
import os

import numpy as np
import pandas as pd
import torch
from torch.nn.attention import SDPBackend, sdpa_kernel

from shared import common
from pretrain import model as M
from pretrain import qgroups
from shared import translate as TR

ROWS = TR.with_form()
KEYS = [(r['survey'], r['variable']) for r in ROWS]
ROW = dict(zip(KEYS, ROWS))
MAPPED = list(dict.fromkeys(v for _, v in KEYS))       # the items with a form on some survey
SURVEYS = list(dict.fromkeys(s for s, _ in KEYS))
C = len(M.CONTEXT)
P = M.PREDICTED
Z0 = ['married', 'n_dep', 'age_range', 'wages']       # taken as right in both sources (the year is the record's own)
LABEL = M.PUF_LABELS[0]                                 # the AGI group label, always shown on the PUF
N_GROUPS = M.LABELS[LABEL]
ADULT = common.ADULT_RANGES
AGE_BASE = 2                                            # the age range without a shift (35-44)
WAGE_CENTRE = 50_000.0                                  # ln(wages / WAGE_CENTRE) is the wage shift's variable
LOSS_START = -5.0                                       # the loss shift of the third start: a loss holder reports with
                                                        # about 1/150 the odds of a gain holder of the same size
ALL_GAINS_START = (5.0, 0.0, -7.0)                      # a, c1 and the loss shift of the fourth start: every gain holder
                                                        # reports (99.3%), a loss holder about 12%, whatever the size
K_ALL = np.round(np.arange(0.50, 1.5001, 0.01), 2)      # the dollar factors k may take when it is fit
K_COARSE = np.round(np.arange(0.50, 1.5001, 0.05), 2)   # tried first; then every 0.01 within 0.04 of the best
CPS = 'cps'                                             # the source whose rows carry a filing flag
CPS_YEARS = [y for y in common.SETTINGS['cps']['years'] if y in M.YEARS]
# The yes-or-no items with a form (presence rows: the SCF's partnership flag, the CEX's Schedules C and F flag). Their
# form has no dollar term: a holder answers yes with chance logistic(a + shifts), a unit with none answers no.
FLAG_ITEMS = [v for v in MAPPED if v in M.COMPUTED_FLAGS]
for _k in KEYS:
    assert (_k[1] in M.AMOUNTS or _k[1] in FLAG_ITEMS) and 'puf' in M.PRESENT_ON[_k[1]], \
        f'{_k}: a form needs an amount or a presence flag the PUF has'
    assert _k[1] not in FLAG_ITEMS or TR.form_scale(ROW[_k]) == (1.0, False), f'{_k}: a yes-or-no item has no dollar factor'


def copy_parts():
    """The parts that copy an item with a form, {survey: {part: total}}: where the item is a computed total whose parts
    the survey also carries, the part whose translation row has the same items as the total's row (every other part's
    row has none, so it is zero on the survey). On the CPS: taxable pensions copies taxable pensions plus taxable IRA
    distributions, whose IRA part is zero."""
    out = {}
    for s, t in KEYS:
        if t not in M.COMPUTED or not all(s in M.PRESENT_ON[p] for p in M.COMPUTED[t]):
            continue
        rows = {r['variable']: r for r in TR.rows(s)}
        parts = M.COMPUTED[t]
        same = [p for p in parts if p in rows and sorted(rows[p]['items']) == sorted(ROW[(s, t)]['items'])]
        zero = [p for p in parts if p in rows and not rows[p]['items']]
        assert len(same) == 1 and parts[same[0]] == 1 and len(same) + len(zero) == len(parts), \
            f'{(s, t)}: a total with a form whose parts the survey carries must split into one part with its items and zeros'
        out.setdefault(s, {})[same[0]] = t
    return out


COPIES = copy_parts()


def shift_names(row):
    """The names of the form's shift parameters, in order."""
    out = []
    for s in row['reporting_form']['zero_chance'].get('shifts', []):
        if s == 'age_range':
            out += [f'age range {k}' for k in range(ADULT) if k != AGE_BASE]
        elif s == 'wages':
            out += ['no wages', 'ln(wages / $50,000)']
    return out


def nearest_cps_year(y):
    """The CPS year nearest the survey year y (the earlier of two that are equally near)."""
    return min(CPS_YEARS, key=lambda c: (abs(c - y), c))


class ReportingForms:
    """The reporting forms of the training records. tr holds them as tensors (train.py's encode), train_rows as rows
    of the training table, gen is the random generator for the draws. model is the network being trained (it gives W);
    tax_model is its averaged copy (it gives the tax side)."""

    def __init__(self, model, tr, train_rows, gen, tax_model):
        self.model, self.tr, self.gen, self.tax_model = model, tr, gen, tax_model
        self.device = device = tr['values'].device
        self.slot = {v: P.index(v) for v in P}
        self.jz = [P.index(v) for v in Z0]
        self.j_label = P.index(LABEL)
        self.j_filer = P.index('filer')
        self.present = {s: torch.tensor([s in M.PRESENT_ON[v] for v in P], device=device) for s in ('puf', CPS)}
        self.puf_share_gates = [(s, m, [b for b in bases if 'puf' in M.PRESENT_ON[P[b]]])
                                for s, (m, bases) in M.SHARE_GATES.items() if 'puf' in M.PRESENT_ON[P[s]]]
        self.use_bf16 = device.type == 'cuda'
        self.tax_eval = M.new_model(device).eval().requires_grad_(False) if self.use_bf16 else tax_model
        self.net_eval = M.new_model(device).eval().requires_grad_(False) if self.use_bf16 else model
        self._eval_synced = not self.use_bf16
        if self.use_bf16:
            for ev in (self.tax_eval, self.net_eval):
                for name, p in ev.named_parameters():
                    if not M.is_head_param(name):
                        p.data = p.data.to(torch.bfloat16)
        self.chunk = M.safe_chunk(len(M.SOURCE_SLOTS['puf']))
        self.cps_chunk = M.safe_chunk(len(M.SOURCE_SLOTS[CPS]))
        self.cps_share_slots = tuple(C + s for s in M.SHARE_GATES if CPS in M.PRESENT_ON[P[s]])
        # The code of a z0: one number per combination of married, dependents, age range and wage band.
        self.z0_mult = torch.tensor([M.N_CHOICES['n_dep'] * M.N_CHOICES['age_range'] * M.N_CHOICES['wages'],
                                     M.N_CHOICES['age_range'] * M.N_CHOICES['wages'], M.N_CHOICES['wages'], 1],
                                    device=device)
        self.aw_stride = int(M.N_CHOICES['age_range'] * M.N_CHOICES['wages'])
        self.z0_stride = int(M.N_CHOICES['married'] * M.N_CHOICES['n_dep'] * self.aw_stride)
        # 1. Each band's amount in PUF-year dollars (the weighted mean of the real PUF amounts in it), for the form's
        #    curve, the wage shift and the logs.
        #    A yes-or-no item has no dollars: its two values (no, yes) count as zero dollars in the logs.
        rep = qgroups.rep_maps()
        self.dollars = {}
        for v in (set(MAPPED) - set(FLAG_ITEMS)) | {'wages'}:
            d = rep[v].set_index('band')['value'].reindex(range(M.N_CHOICES[v])).to_numpy(float)
            assert not np.isnan(d).any(), f'{v}: a band with no amount in the PUF map'
            self.dollars[v] = torch.tensor(d, dtype=torch.float64, device=device)
        for v in FLAG_ITEMS:
            self.dollars[v] = torch.zeros(M.N_CHOICES[v], dtype=torch.float64, device=device)
        self.log_abs_d = {v: torch.log(d.abs().clamp(min=1.0)) for v, d in self.dollars.items()}
        self.is_loss = {v: (d < 0).double() for v, d in self.dollars.items()}
        # 2. The PUF's share of returns in each AGI group: the prior over the label when the tax side is asked given z0.
        puf = train_rows[(train_rows['source'] == 'puf').to_numpy()]
        pw = puf.groupby(LABEL)['weight'].sum().reindex(range(N_GROUPS), fill_value=0.0).to_numpy(float)
        assert (pw > 0).all(), 'an AGI group with no PUF return'
        self.log_prior = torch.tensor(np.log(pw / pw.sum()), dtype=torch.float64, device=device)
        # 3. Each survey's training records, their survey weights, record ids and years; for the surveys without a
        #    filing flag, each record's CPS year and the log of the tax data's filers and non-filers in its year.
        self.recs, self.weight, self.ids, self.years, self.year_t, self.z0_t = {}, {}, {}, {}, {}, {}
        self.cps_year, self.log_f, self.log_n = {}, {}, {}
        counts = {}
        for s in SURVEYS:
            sel = (train_rows['source'] == s).to_numpy()
            self.recs[s] = tr[s].nonzero().squeeze(1)
            frame = train_rows[sel].reset_index(drop=True)
            self.weight[s] = torch.tensor(frame['weight'].to_numpy(float), device=device)
            self.ids[s] = frame['record_id'].to_numpy()
            yr = frame['year'].to_numpy()
            self.years[s] = yr
            self.year_t[s] = torch.tensor(yr, dtype=torch.long, device=device)
            self.z0_t[s] = self.z0_code(tr['values'][self.recs[s], C:])
            if s != CPS:
                for y in np.unique(yr):
                    if int(y) not in counts:
                        T = pd.read_parquet(f'{common.DATA}/tax_data_{int(y)}.parquet', columns=['weight', 'filer'])
                        counts[int(y)] = (T.loc[T.filer == 1, 'weight'].sum(), T.loc[T.filer == 0, 'weight'].sum())
                self.cps_year[s] = torch.tensor([M.YEARS.index(nearest_cps_year(int(y))) for y in yr], device=device)
                self.log_f[s] = torch.tensor([math.log(counts[int(y)][0]) for y in yr], dtype=torch.float64, device=device)
                self.log_n[s] = torch.tensor([math.log(counts[int(y)][1]) for y in yr], dtype=torch.float64, device=device)
        # 4. For each row: the records in a year with the form, what each reported, which answers are known (an answer
        #    the survey withheld is missing: the SCF's code -9), the form's shift variables, whether it has the loss
        #    shift, its dollar factor (and term 2 as chances over bands), and the parameters (a, c1, shifts, and the
        #    loss shift) to start from: half of holders report at $100, no shifts.
        self.form_year, self.rep, self.known, self.X, self.theta, self.k, self.T, self.shifts = {}, {}, {}, {}, {}, {}, {}, {}
        self.loss_term, self.head = {}, {}
        for key in KEYS:
            # The parameters before the shifts: a and c1, or a alone for a yes-or-no item (no dollar term).
            self.head[key] = 1 if key[1] in FLAG_ITEMS else 2
            s, v = key
            self.form_year[key] = torch.tensor([TR.has_form(ROW[key], int(y)) for y in self.years[s]], device=device)
            self.rep[key] = tr['rep_band'][v][self.recs[s]]
            self.known[key] = self.rep[key] >= 0
            withheld = self.form_year[key] & ~self.known[key]
            common.say(f'  reporting forms {key}: records with the answer withheld (the withheld-answer form: drawn '
                       f'among losses, left out of the fit): {int(withheld.sum()):,}, '
                       f'{100 * float(self.weight[s][withheld].sum() / self.weight[s].sum()):.3f}% of the survey\'s weight')
            assert bool((self.form_year[key] & self.known[key]).any()), f'{key}: no known answer in a year with the form'
            self.loss_term[key] = bool((self.dollars[v] < 0).any())
            # The only withheld answer the surveys code is a loss of unknown size (the SCF's -9), so the item must be
            # able to be a loss.
            assert self.loss_term[key] or not bool(withheld.any()), \
                f'{key}: answers withheld on an item that cannot be a loss'
            self.X[key] = self.shift_variables(key)
            self.shifts[key] = shift_names(ROW[key])
            self.theta[key] = self.default_start(key)
            k, fit_k = TR.form_scale(ROW[key])
            self.k[key] = k
            self.T[key] = {float(kk): self.scale_matrix(v, float(kk)) for kk in (K_ALL if fit_k else [k])} \
                if (fit_k or k != 1.0) else None
        # 5. The totals each survey carries that have a part with a form, recomputed from their parts after each draw;
        #    and, on the CPS, the reported values of the items with a form and of those totals, which a row carries
        #    while its filing flag is 0.
        self.totals_setup()
        self.copies_setup()
        self.restore_cols = {}
        if CPS in SURVEYS:
            cols = [self.slot[v] for ss, v in KEYS if ss == CPS] + [self.slot[t] for t in self.totals.get(CPS, {})] \
                + [self.slot[p] for p in self.copies.get(CPS, {})]
            self.restore_cols[CPS] = torch.tensor([C + j for j in cols], device=device)
            self.reported_cps = tr['values'][self.recs[CPS]][:, self.restore_cols[CPS]].clone()
        self.log, self.fit_log, self.side_log = [], [], []
        # 6. The answers kept within one survey's forms step (see asked), and the survey's items in order.
        self.kept, self.kept_items = None, []
        for s in SURVEYS:
            common.say(f'  reporting forms {s}: {len(self.recs[s]):,} training records; '
                       + ', '.join(f'{v} (zero-reporters {int((self.form_year[(s, v)] & (self.rep[(s, v)] == 0)).sum()):,}, '
                                   f'shifts {self.shifts[(s, v)]}{" and the loss shift" if self.loss_term[(s, v)] else ""}, '
                                   f'k {self.k[(s, v)]}'
                                   f'{" fit" if TR.form_scale(ROW[(s, v)])[1] else ""})' for ss, v in KEYS if ss == s)
                       + (f'; totals recomputed from drawn parts: {list(self.totals[s])}' if s in self.totals else ''))
        common.say('  tax data filers and non-filers by survey year (millions): '
                   + ', '.join(f'{y}: {f / 1e6:.2f}, {n / 1e6:.2f}' for y, (f, n) in sorted(counts.items())))

    # ---- The form ----

    def shift_variables(self, key):
        """Each survey record's variables for the form's shifts [records, shifts]: an indicator for each age range but
        35-44, and for wages an indicator of none and ln(wages / $50,000) for the rest (each from its band's amount)."""
        s = key[0]
        vals = self.tr['values'][self.recs[s]]
        cols = []
        for sh in ROW[key]['reporting_form']['zero_chance'].get('shifts', []):
            if sh == 'age_range':
                a = vals[:, C + self.slot['age_range']]
                act = self.form_year[key]
                assert bool(((a >= 0) & (a < ADULT))[act].all()), f'{key}: a record with no adult age range'
                cols += [(a == k).double() for k in range(ADULT) if k != AGE_BASE]
            elif sh == 'wages':
                d = self.dollars['wages'][vals[:, C + self.slot['wages']].clamp(min=0)]
                cols += [(d <= 0).double(), torch.where(d > 0, torch.log(d.clamp(min=1.0) / WAGE_CENTRE), torch.zeros_like(d))]
        return torch.stack(cols, 1) if cols else torch.zeros(len(vals), 0, dtype=torch.float64, device=self.device)

    def scale_matrix(self, v, k):
        """Term 2 as chances over bands: T[b, r] is the chance that k times a real PUF amount in band b falls in band
        r, from the PUF map's records in band b (weighted). A band with no real record uses its one amount."""
        mp = _puf_map(v)
        edge = common.edges()[f'puf/{common.PUF_YEAR}/{v}']
        nb = M.N_CHOICES[v]
        fp = M.BAND_LAYOUT[v]['first_positive']
        x, w, b = mp['value'].to_numpy(float), mp['weight'].to_numpy(float), mp['band'].to_numpy()
        kx = k * x
        r = np.zeros(len(kx), dtype=np.int64)
        neg, pos = kx < 0, kx > 0
        if neg.any():
            r[neg] = 1 + np.searchsorted(np.array(edge['negative']['cuts']), kx[neg], side='left')
        r[pos] = fp + np.searchsorted(np.array(edge['positive']['cuts']), kx[pos], side='left')
        T = np.zeros((nb, nb))
        np.add.at(T, (b, r), np.maximum(w, 1e-12))
        assert (T.sum(1) > 0).all(), f'{v}: a band with no amount in the PUF map'
        T = T / T.sum(1, keepdims=True)
        return torch.tensor(T, dtype=torch.float64, device=self.device)

    def report_logit(self, key, theta, idx):
        """The log-odds that a holder reports, for records idx and every band [records, bands]: a + c1 x ln|d| + the
        shifts, plus the loss shift (the last parameter) on the loss bands of an item with losses. A yes-or-no item has
        no dollar term: a + the shifts."""
        v = key[1]
        nx, h = self.X[key].shape[1], self.head[key]
        lo = theta[0] + (self.X[key][idx] @ theta[h:h + nx])[:, None]
        if h == 2:
            lo = lo + theta[1] * self.log_abs_d[v][None, :]
        else:
            lo = lo.expand(-1, M.N_CHOICES[v])
        if self.loss_term[key]:
            lo = lo + theta[h + nx] * self.is_loss[v][None, :]
        return lo

    def answer_chance(self, key, theta, k, rep, idx):
        """The log of g for records idx: the chance that a unit with each band gives the record's answer rep
        [records, bands]. A unit with none answers none. A holder answers none with chance 1 - rho; otherwise it
        reports, and its answer falls in band r with chance T[b, r] (with k = 1, r = b). An answer the survey withheld
        (rep below zero: the SCF's code -9, a loss of unknown size) has the withheld-answer form, a known code with no
        parameters: the same chance for every loss band (log 0 here; a constant does not change a record's draw) and
        none for zero or a gain."""
        lo = self.report_logit(key, theta, idx)
        log_rho, log_not = torch.nn.functional.logsigmoid(lo), torch.nn.functional.logsigmoid(-lo)
        nb = lo.shape[1]
        is0 = torch.zeros(nb, dtype=torch.bool, device=self.device)
        is0[0] = True
        none = torch.full_like(lo, -math.inf)
        g_zero = torch.where(is0[None, :], torch.zeros_like(lo), log_not)
        if self.T[key] is None:
            hit = torch.arange(nb, device=self.device)[None, :] == rep.clamp(min=0)[:, None]
            g_amt = torch.where(hit, log_rho, none)
        else:
            g_amt = log_rho + torch.log(self.T[key][float(round(k, 2))][:, rep.clamp(min=0)].T)
        g_amt = torch.where(is0[None, :], none, g_amt)
        loss = (self.dollars[key[1]] < 0)[None, :]
        g_withheld = torch.where(loss, torch.zeros_like(lo), none)
        return torch.where((rep < 0)[:, None], g_withheld, torch.where((rep == 0)[:, None], g_zero, g_amt))

    def default_start(self, key, loss_shift=0.0):
        """The parameters every form starts from at its first fit: half of holders report at $100, no shifts, and on
        an item with losses the loss shift at loss_shift (0: losses reported as gains of the same size). A yes-or-no
        item starts with half of holders reporting (a = 0), no shifts."""
        head = [-math.log(100.0), 1.0] if self.head[key] == 2 else [0.0]
        return torch.tensor(head + [0.0] * len(self.shifts[key])
                            + ([loss_shift] if self.loss_term[key] else []), dtype=torch.float64, device=self.device)

    def all_gains_start(self, key):
        """The fourth start of an item with losses: every gain holder reports and a loss holder reports about 12%, at
        any size (a = 5, c1 = 0, no shifts, loss shift -7: logistic(5) = 99.3%, logistic(5 - 7) = 11.9%)."""
        a, c1, d = ALL_GAINS_START
        return torch.tensor([a, c1] + [0.0] * len(self.shifts[key]) + [d], dtype=torch.float64, device=self.device)

    def fit(self, key, act, f, epoch):
        """Fits the form's parameters for a row by maximum likelihood: the weighted sum over the records act of
        log(sum over bands of f x g). f is the tax side given z0 [records act, bands]. With k fit, k is chosen over a
        grid (steps of 0.05, then 0.01 within 0.04 of the best), with term 1 fit for each k.
        Each fit is run from several starts, on the same tax side and records: from the previous pass's parameters
        (the warm start), from the default start, and on an item with losses also from the default start with the loss
        shift at -5 (loss holders report rarely) and from a start where every gain holder reports and a loss holder
        reports about 12%. The one with the highest likelihood is kept; a tie keeps the earlier start in that order, so
        the warm start first. A warm start alone can stay where an earlier pass left it; the default start alone is
        sometimes worse. The third and fourth starts are needed because a fit can stop where every holder reports:
        there the chance of reporting is 1 whatever the loss shift is, so the loss shift has no slope and a start at 0
        cannot move it (SCF rents, 18 November 2026: explore/2026-11-17/reporting_form_real/RESULTS_LOSSES.md, section
        5). The third start alone missed the better fit on the SCF Schedule E total while the tax side held fewer
        holders than the SCF reports; the fourth found it (explore/2026-11-19/next_round/RESULTS_PRECHECK.md)."""
        rep, w = self.rep[key][act], self.weight[key[0]][act]
        logf = torch.log(f.clamp(min=1e-300))
        s, v = key
        nx, h = self.X[key].shape[1], self.head[key]
        nb = f.shape[1]
        w_tot = float(w.sum())

        if self.T[key] is None:
            # Group records that share the same inputs to the likelihood (exact when k = 1, T is None): zero-reporters
            # with the same (z0, survey year) [or z0 alone on CPS] share f and X; positive reporters add a constant
            # sum(w * log f[i, rep]) plus a single logsigmoid term grouped by (age_range, wages, rep) since X depends
            # only on age_range and wages. Group weights are summed on CPU with np.bincount so addition order is
            # deterministic across runs with the same seed.
            assert bool((rep >= 0).all()), f'{key}: withheld answer in fit'
            assert set(ROW[key]['reporting_form']['zero_chance'].get('shifts', [])) <= {'age_range', 'wages'}, \
                f'{key}: pos_m grouping assumes shifts depend only on age_range and wages'
            lad, is_loss = self.log_abs_d[v], self.is_loss[v]
            has_loss = self.loss_term[key]
            zero_m = rep == 0
            pos_m = ~zero_m
            if bool(zero_m.any()):
                act_z = act[zero_m]
                gkey = self.z0_t[s][act_z] if s == CPS else (self.year_t[s][act_z] - 2000) * self.z0_stride + self.z0_t[s][act_z]
                ug, inv_g = torch.unique(gkey, return_inverse=True)
                first_z = torch.empty(len(ug), dtype=torch.long, device=self.device)
                first_z.scatter_(0, inv_g, torch.arange(len(inv_g), device=self.device))
                w_z_sum = np.bincount(inv_g.cpu().numpy(), weights=w[zero_m].double().cpu().numpy(), minlength=len(ug))
                w_zg = torch.tensor(w_z_sum, dtype=torch.float64, device=self.device)
                logf_zg = logf[zero_m][first_z]
                X_zg = self.X[key][act_z[first_z]]
            else:
                w_zg = logf_zg = X_zg = None
            if bool(pos_m.any()):
                act_p, rep_p, w_p = act[pos_m], rep[pos_m], w[pos_m].double()
                c_pos = float((w_p * logf[pos_m].gather(1, rep_p[:, None]).squeeze(1)).sum())
                pkey = (self.z0_t[s][act_p] % self.aw_stride) * nb + rep_p
                up, inv_p = torch.unique(pkey, return_inverse=True)
                first_p = torch.empty(len(up), dtype=torch.long, device=self.device)
                first_p.scatter_(0, inv_p, torch.arange(len(inv_p), device=self.device))
                w_p_sum = np.bincount(inv_p.cpu().numpy(), weights=w_p.cpu().numpy(), minlength=len(up))
                w_pg = torch.tensor(w_p_sum, dtype=torch.float64, device=self.device)
                X_pg = self.X[key][act_p[first_p]]
                rep_pg = rep_p[first_p]
                lad_pg, loss_pg = lad[rep_pg], is_loss[rep_pg]
            else:
                c_pos = 0.0
                w_pg = X_pg = lad_pg = loss_pg = None

            logf0 = logf_zg[:, 0] if w_zg is not None else None
            logf1 = logf_zg[:, 1:] if w_zg is not None else None
            lad1, is_loss1 = lad[1:], is_loss[1:]

            def collapsed_ll(th):
                val = torch.zeros((), dtype=torch.float64, device=self.device)
                if w_zg is not None:
                    lo_z = th[0] + (X_zg @ th[h:h + nx])[:, None]
                    lo_z = lo_z + th[1] * lad1[None, :] if h == 2 else lo_z.expand(-1, nb - 1)
                    if has_loss:
                        lo_z = lo_z + th[h + nx] * is_loss1[None, :]
                    lse1 = torch.logsumexp(logf1 + torch.nn.functional.logsigmoid(-lo_z), 1)
                    val = val + (w_zg * torch.logaddexp(logf0, lse1)).sum()
                if w_pg is not None:
                    lo_p = th[0] + (X_pg @ th[h:h + nx])
                    if h == 2:
                        lo_p = lo_p + th[1] * lad_pg
                    if has_loss:
                        lo_p = lo_p + th[h + nx] * loss_pg
                    val = val + (w_pg * torch.nn.functional.logsigmoid(lo_p)).sum()
                return val

            def run(k, theta0):
                th = theta0.clone().requires_grad_(True)
                opt = torch.optim.LBFGS([th], lr=1.0, max_iter=200, tolerance_grad=1e-10, tolerance_change=1e-14,
                                        history_size=20, line_search_fn='strong_wolfe')

                def closure():
                    opt.zero_grad()
                    loss = -collapsed_ll(th) / w_tot
                    loss.backward()
                    return loss
                opt.step(closure)
                with torch.no_grad():
                    out = (float(collapsed_ll(th)) + c_pos) / w_tot
                    return (th.detach(), out) if math.isfinite(out) else (theta0, -math.inf)
        else:
            def run(k, theta0):
                # A k under which some record's answer cannot arise from any band gives a likelihood of zero: it is ruled
                # out without a fit.
                with torch.no_grad():
                    ll0 = torch.logsumexp(logf + self.answer_chance(key, theta0, k, rep, act), 1)
                if not bool(torch.isfinite(ll0).all()):
                    return theta0, -math.inf
                th = theta0.clone().requires_grad_(True)
                opt = torch.optim.LBFGS([th], lr=1.0, max_iter=200, tolerance_grad=1e-10, tolerance_change=1e-14,
                                        history_size=20, line_search_fn='strong_wolfe')

                def closure():
                    opt.zero_grad()
                    ll = torch.logsumexp(logf + self.answer_chance(key, th, k, rep, act), 1)
                    loss = -(w * ll).sum() / w_tot
                    loss.backward()
                    return loss
                opt.step(closure)
                with torch.no_grad():
                    ll = torch.logsumexp(logf + self.answer_chance(key, th, k, rep, act), 1)
                    out = float((w * ll).sum() / w_tot)
                    return (th.detach(), out) if math.isfinite(out) else (theta0, -math.inf)

        def run_both(k):
            """The fit from each start; the best one, the likelihood from each start ({start: likelihood}), and which
            start was kept."""
            starts = [('warm', self.theta[key]), ('default', self.default_start(key))]
            if self.loss_term[key]:
                starts.append(('default, loss shift -5', self.default_start(key, LOSS_START)))
                starts.append(('every gain holder reports', self.all_gains_start(key)))
            best_, lls = None, {}
            for name, th0 in starts:
                th_, ll_ = run(k, th0)
                lls[name] = ll_
                if best_ is None or ll_ > best_[1]:
                    best_ = (th_, ll_, name)
            return best_[0], best_[1], lls, best_[2]

        k0, fit_k = TR.form_scale(ROW[key])
        if not fit_k:
            th, ll, lls, kept = run_both(k0)
            n_tried = 1
        else:
            best, tried = None, {}
            for step in ('coarse', 'fine'):
                grid = K_COARSE if step == 'coarse' else K_ALL[np.abs(K_ALL - best[0]) <= 0.0401]
                for kk in grid:
                    kk = float(kk)
                    if kk in tried:
                        continue
                    th_k, ll_k, lls_k, kept_k = run_both(kk)
                    tried[kk] = ll_k
                    if best is None or ll_k > best[2]:
                        best = (kk, th_k, ll_k, lls_k, kept_k)
            k0, th, ll, lls, kept = best
            assert math.isfinite(ll), f'{key}: no dollar factor between 0.5 and 1.5 can give every answer'
            n_tried = len(tried)
        assert math.isfinite(ll), f'{key}: the fit gives some answer a chance of zero'
        self.theta[key], self.k[key] = th, k0
        nx, h = self.X[key].shape[1], self.head[key]
        delta = float(th[h + nx]) if self.loss_term[key] else float('nan')
        c1 = float(th[1]) if h == 2 else float('nan')        # a yes-or-no item has no dollar term
        nan = float('nan')
        logistic = lambda x: 100 / (1 + float(np.exp(np.clip(-x, -700, 700))))
        row = {'pass': epoch, 'survey': key[0], 'item': key[1], 'log-likelihood per unit': ll,
               'log-likelihood per unit, warm start': lls['warm'], 'log-likelihood per unit, default start': lls['default'],
               'log-likelihood per unit, default start with loss shift -5': lls.get('default, loss shift -5', nan),
               'log-likelihood per unit, every gain holder reports start': lls.get('every gain holder reports', nan),
               'start kept': kept, 'k': k0,
               'k values tried': n_tried, 'a': float(th[0]), 'c1': c1,
               'half report at ($)': float(np.exp(np.clip(-float(th[0]) / c1, -700, 700))) if h == 2 and c1 > 0 else nan,
               **{f'reports at ${x:,} (%)': logistic(float(th[0]) + c1 * math.log(x)) if h == 2 else nan
                  for x in (50, 500, 5000, 50000)},
               'yes-or-no item: a holder reports, age 35-44 with $50,000 of wages (%)': logistic(float(th[0])) if h == 1
               else nan,
               'loss shift': delta,
               'reports at a $5,000 loss (%)': logistic(float(th[0]) + c1 * math.log(5000) + delta)
               if self.loss_term[key] else nan,
               **{n: float(x) for n, x in zip(self.shifts[key], th[h:h + nx])}}
        self.fit_log.append(row)
        return row

    # ---- The tax side: filers from the network under the PUF's label, mixed over the AGI groups ----

    def puf_rows(self, keys, shown):
        """Records as the PUF would see them: the PUF label and year, the slots in shown (a mask over the predicted
        slots) shown with the values in keys [records, predicted], every other PUF slot hidden, slots the PUF lacks
        absent. A shown slot whose value is missing on a record (-1: an answer the survey withheld) is hidden on that
        record. One copy of each record for each AGI group, with the label set to the group."""
        n = len(keys)
        pres = self.present['puf']
        v = torch.zeros(n, C + len(P), dtype=torch.long, device=self.device)
        v[:, 0], v[:, 1] = M.SOURCES.index('puf'), M.YEARS.index(common.PUF_YEAR)
        v[:, C:] = torch.where(pres[None, :], keys.clamp(min=0), torch.full_like(keys, -1))
        hid = (pres & ~shown)[None, :] | (pres & shown)[None, :] & (keys < 0)
        hid[:, self.j_label] = False
        v, hid = v.repeat_interleave(N_GROUPS, 0), hid.repeat_interleave(N_GROUPS, 0)
        v[:, C + self.j_label] = torch.arange(N_GROUPS, device=self.device).repeat(n)
        return M.share_presence(v, hid)

    @torch.no_grad()
    def puf_call(self, keys, shown, read, full=(), net=None, shown_cols=None):
        """Runs the network under the PUF label for each record and AGI group. For each slot in read, the log of the
        chance of the record's own value [records, groups], 0 where the value is missing (no information); for each
        slot in full, the logs of the chances of every value [records, groups, values]."""
        assert self._eval_synced, 'bfloat16 evaluation copies must be synced in refit before puf_call'
        n = len(keys)
        out = {j: [] for j in read}
        out_full = {j: [] for j in full}
        target_js = list(dict.fromkeys(list(read) + list(full)))
        drop_slots, no_pad = (), False
        if shown_cols is not None:
            ss = set(shown_cols)
            drop_slots = tuple(C + s for s, m, bases in self.puf_share_gates if m not in ss or any(b not in ss for b in bases))
            no_pad = len(drop_slots) == len(self.puf_share_gates)
        step = max(1, self.chunk // N_GROUPS)
        puf_net = self.tax_eval if net is None else net
        for a in range(0, n, step):
            kk = keys[a:a + step]
            v, hid = self.puf_rows(kk, shown)
            lp = M.log_probs_as(puf_net, v, hid, 'puf',
                                target_js=target_js, drop_slots=drop_slots, no_pad=no_pad)
            m = len(kk)
            for j in read:
                val = kk[:, j].clamp(min=0).repeat_interleave(N_GROUPS)
                r = lp(j).gather(1, val[:, None]).squeeze(1).double().view(m, N_GROUPS)
                out[j].append(torch.where((kk[:, j] < 0)[:, None], torch.zeros_like(r), r))
            for j in full:
                out_full[j].append(lp(j)[:, :M.N_CHOICES[P[j]]].double().view(m, N_GROUPS, -1))
        return {j: torch.cat(x) for j, x in out.items()}, {j: torch.cat(x) for j, x in out_full.items()}

    def z0_code(self, keys):
        return (keys[:, self.jz].clamp(min=0) * self.z0_mult).sum(1)

    # ---- Asking the network once for each distinct question, under the PUF's label ----
    # A call's answer for a record depends only on what the call shows of the record: for each shown slot, its value,
    # or that the value is missing (an answer the survey withheld: the slot is then hidden on that record, puf_rows).
    # A slot that is not shown enters as the mask token whatever its value, and a share's presence depends only on
    # shown values (model.share_presence). So the network is run once for each distinct combination of the shown
    # slots, each slot taken as its value or as "missing", and every record takes its combination's answer. Example:
    # on the SCF, the chance of dividends given z0 and taxable interest is asked for every record drawn for another
    # item, but those records hold far fewer distinct combinations of z0 and interest.
    # Within one survey's forms step the network does not change, and the draws go through the items in order. The
    # question "the next item given z0 and the first k items" is therefore asked again, with the same values for the
    # records that have not changed, by every later item's draw. Its answers are kept (self.kept) for the rest of the
    # survey and only combinations not yet asked are run.
    # Distinct combinations are run directly without padding to a full chunk: small GPU batches can differ in the last
    # mantissa bits of bfloat16/TF32 matmuls, which is well within sampling noise. The non-filers' calls under the CPS's
    # label are not split this way (see nonfiler_side).

    def kept_slots(self, cols):
        """The slots whose answers are kept for a question that shows the columns cols, or None if the answers are not
        kept. Kept: a question that shows z0 in full and then the survey's first items in order (every later draw asks
        it again), and step 1's questions that show part of z0 (no draw asks these again; they are a few
        combinations). For each, every slot a later question of the same kind may read."""
        items = [self.slot[v] for v in self.kept_items]
        z = len([j for j in cols if j in self.jz])
        if cols[:z] != self.jz[:z] or (z < len(self.jz) and len(cols) > z):
            return None
        if z < len(self.jz):
            return self.jz[z:]
        k = len(cols) - z
        if cols[z:] != items[:k]:
            return None
        return items[k:]

    def asked(self, keys, cols, slots, net=None):
        """The network's log-chances, under the PUF's label, of every value of each slot in slots, with the columns
        cols of keys shown (a missing value, below zero, hidden on its record as puf_rows does). Runs the network once
        for each distinct combination of the shown columns. Returns {slot: [distinct, groups, values]} and each
        record's index among the distinct combinations."""
        # 1. The distinct combinations of the shown columns as the network sees them: each value, or -1 for a missing
        #    one (every value below zero is hidden alike). A missing value is kept apart from a zero, which is shown.
        sub = keys[:, cols].clamp(min=-1)
        if sub.shape[1] == 0:
            sub = torch.zeros(len(keys), 1, dtype=torch.long, device=self.device)
        u, inv = torch.unique(sub, dim=0, return_inverse=True)
        uk = torch.zeros(len(u), len(P), dtype=torch.long, device=self.device)
        if cols:
            uk[:, cols] = u
        shown = torch.zeros(len(P), dtype=torch.bool, device=self.device)
        shown[cols] = True

        def run(rows, sl):
            return self.puf_call(uk[rows], shown, [], sl, net=net, shown_cols=cols)[1]

        # 2. A question no later draw asks again is run on its distinct combinations alone.
        keep = self.kept_slots(cols) if (self.kept is not None and net is None) else None
        if keep is None:
            return run(torch.arange(len(u), device=self.device), list(slots)), inv
        assert set(slots) <= set(keep), f'{slots}: not among the kept slots {keep}'
        # 3. Otherwise the combinations already asked keep their answers and only the new ones are run. old_u holds
        #    the combinations asked so far, old_out their answers.
        old_u, old_out = self.kept.get(tuple(cols), (u[:0], {j: None for j in keep}))
        n_old = len(old_u)
        both, at = torch.unique(torch.cat([old_u, u]), dim=0, return_inverse=True)
        seen = torch.zeros(len(both), dtype=torch.bool, device=self.device)
        seen[at[:n_old]] = True
        new = (~seen[at[n_old:]]).nonzero().squeeze(1)
        if len(new):
            out = run(new, keep)
            old_out = {j: out[j] if old_out[j] is None else torch.cat([old_out[j], out[j]]) for j in keep}
            old_u = torch.cat([old_u, u[new]])
            self.kept[tuple(cols)] = (old_u, old_out)
        # 4. Each distinct combination's place among those kept.
        place = torch.empty(len(both), dtype=torch.long, device=self.device)
        place[at[:n_old]] = torch.arange(n_old, device=self.device)
        place[at[n_old:][new]] = torch.arange(n_old, n_old + len(new), device=self.device)
        return {j: old_out[j][place[at[n_old:]]] for j in slots}, inv

    def own_value(self, lp, inv, keys, j):
        """From asked's answers for slot j [distinct, groups, values]: the log-chance of each record's own value of
        slot j in each group [records, groups], 0 where the value is missing (no information), as puf_call gives."""
        val = keys[:, j].clamp(min=0)
        r = lp[inv[:, None], torch.arange(N_GROUPS, device=self.device)[None, :], val[:, None]]
        return torch.where((keys[:, j] < 0)[:, None], torch.zeros_like(r), r)

    def tax_side(self, keys, given, items, z0_logw=None, net=None):
        """The filers' side for records with values keys [records, predicted]: each item's distribution given z0 and
        the slots in given (in order), mixed over the AGI groups. P(group | z0, given) is proportional to the group's
        share of returns times the network's chances, within the group, of the record's z0 and then of each given
        value, one slot at a time. z0_logw, if given, holds the first part for each record. Returns {item: [records,
        bands]}, the log weight of each group given z0 alone [records, groups], and the log of P_PUF(z0, given)
        [records]."""
        cols = []
        if z0_logw is None:
            logw = self.log_prior[None, :].expand(len(keys), -1).clone()
            for j in self.jz:
                lp, inv = self.asked(keys, cols, [j], net=net)
                logw = logw + self.own_value(lp[j], inv, keys, j)
                cols = cols + [j]
        else:
            logw = z0_logw.clone()
            cols = list(self.jz)
        w0 = logw.clone()
        for g in given:
            j = self.slot[g]
            lp, inv = self.asked(keys, cols, [j], net=net)
            logw = logw + self.own_value(lp[j], inv, keys, j)
            cols = cols + [j]
        full, inv = self.asked(keys, cols, [self.slot[v] for v in items], net=net)
        pg = torch.softmax(logw, 1)
        return {v: (pg[:, :, None] * full[self.slot[v]][inv].exp()).sum(1) for v in items}, w0, torch.logsumexp(logw, 1)

    # ---- The tax side: non-filers from the network under the CPS's label, filing flag 0 ----

    def cps_rows(self, keys, years, shown, filer_shown):
        """Records as the CPS would see them at the CPS years given (indices into YEARS): the slots in shown shown with
        the values in keys (hidden on a record where the value is missing), the filing flag shown as 0 if filer_shown
        (else hidden), every other CPS slot hidden, slots the CPS lacks absent."""
        n = len(keys)
        pres = self.present[CPS]
        v = torch.zeros(n, C + len(P), dtype=torch.long, device=self.device)
        v[:, 0], v[:, 1] = M.SOURCES.index(CPS), years
        v[:, C:] = torch.where(pres[None, :], keys.clamp(min=0), torch.full_like(keys, -1))
        v[:, C + self.j_filer] = 0
        sh = shown.clone()
        sh[self.j_filer] = filer_shown
        hid = (pres & ~sh)[None, :] | (pres & sh)[None, :] & (keys < 0)
        return M.share_presence(v, hid)

    @torch.no_grad()
    def cps_call(self, keys, years, shown, filer_shown, read, full=(), net=None):
        """Runs the network under the CPS label (bfloat16 encoder + float32 heads on CUDA), splitting rows by which
        share-gated slots (spouse_wage_share, spouse_se_share) are present so every sub-batch drops absent share slots
        and runs unmasked (no_pad=True). For each slot in read, the log of the chance of the record's own value (for
        the filing flag, of 0) [records], 0 where missing; for each slot in full, the logs of every value."""
        assert self._eval_synced or net is not None, 'bfloat16 evaluation copies must be synced in refit before cps_call'
        out = {j: [] for j in read}
        out_full = {j: [] for j in full}
        target_js = list(dict.fromkeys(list(read) + list(full)))
        cps_net = self.tax_eval if net is None else net
        for a in range(0, len(keys), self.cps_chunk):
            kk, yy = keys[a:a + self.cps_chunk], years[a:a + self.cps_chunk]
            v, hid = self.cps_rows(kk, yy, shown, filer_shown)
            m = len(kk)
            pat = torch.zeros(m, dtype=torch.long, device=self.device)
            for bit, s_idx in enumerate(self.cps_share_slots):
                pat |= (v[:, s_idx] >= 0).long() << bit
            lp_buf = {j: torch.empty(m, M.N_CHOICES[P[j]], dtype=torch.float32, device=self.device) for j in target_js}
            for p_val in range(1 << len(self.cps_share_slots)):
                sel = (pat == p_val).nonzero().squeeze(1)
                if len(sel) == 0:
                    continue
                drop = tuple(s_idx for bit, s_idx in enumerate(self.cps_share_slots) if not (p_val & (1 << bit)))
                lp = M.log_probs_as(cps_net, v[sel], hid[sel], CPS, target_js=target_js, drop_slots=drop, no_pad=True)
                for j in target_js:
                    lp_buf[j][sel] = lp(j)
            for j in read:
                val = torch.zeros(m, dtype=torch.long, device=self.device) if j == self.j_filer else kk[:, j].clamp(min=0)
                r = lp_buf[j].gather(1, val[:, None]).squeeze(1).double()
                out[j].append(r if j == self.j_filer else torch.where(kk[:, j] < 0, torch.zeros_like(r), r))
            for j in full:
                out_full[j].append(lp_buf[j][:, :M.N_CHOICES[P[j]]].double())
        return {j: torch.cat(x) for j, x in out.items()}, {j: torch.cat(x) for j, x in out_full.items()}

    def nonfiler_side(self, keys, years, given, items, net=None, z0_logq=None):
        """The non-filers' side for records with values keys at CPS years: each item's distribution given z0, the
        filing flag 0 and the slots in given, and the log of P_CPS(z0, given | not filing). A slot the CPS does not
        measure is zero for every non-filer: an item's distribution is all at zero, and a given amount other than zero
        has chance zero. A given amount that is missing on a record (withheld by the survey) says nothing. z0_logq, if
        given, holds the first part (the chances of z0 and of the filing flag 0) for each record: step 1 computes it
        once for each CPS year and z0, and the draws reuse it."""
        n = len(keys)
        shown = torch.zeros(len(P), dtype=torch.bool, device=self.device)
        if z0_logq is None:
            logp = torch.zeros(n, dtype=torch.float64, device=self.device)
            for j in self.jz:
                r, _ = self.cps_call(keys, years, shown, False, [j], net=net)
                logp = logp + r[j]
                shown = shown.clone()
                shown[j] = True
            r, _ = self.cps_call(keys, years, shown, False, [self.j_filer], net=net)
            logp = logp + r[self.j_filer]
        else:
            logp = z0_logq.clone()
            shown[self.jz] = True
        for g in given:
            j = self.slot[g]
            if CPS in M.PRESENT_ON[g]:
                r, _ = self.cps_call(keys, years, shown, True, [j], net=net)
                logp = logp + r[j]
                shown = shown.clone()
                shown[j] = True
            else:
                assert not (g in M.COMPUTED_FLAGS and any(CPS in M.PRESENT_ON[q] for q in M.COMPUTED_FLAGS[g])), \
                    f'{g}: a given presence flag whose parts the CPS carries is not handled on the non-filers\' side'
                logp = logp + torch.where(keys[:, j] <= 0, 0.0, -math.inf).double()
        # The items' distributions; the network is not run when none of the items is on the CPS (its answer would not
        # be used: a non-filer holds none of such an item).
        on = [v for v in items if CPS in M.PRESENT_ON[v]]
        full = self.cps_call(keys, years, shown, True, [], [self.slot[v] for v in on], net=net)[1] if on else {}
        out = {}
        for v in items:
            if v in on:
                out[v] = full[self.slot[v]].exp()
            elif v in M.COMPUTED_FLAGS and any(CPS in M.PRESENT_ON[q] for q in M.COMPUTED_FLAGS[v]):
                out[v] = self.nonfiler_flag(keys, years, shown, v, net)
            else:
                out[v] = torch.zeros(n, M.N_CHOICES[v], dtype=torch.float64, device=self.device)
                out[v][:, 0] = 1.0
        return out, logp

    def nonfiler_flag(self, keys, years, shown, v, net=None):
        """The non-filers' chances of a presence flag the CPS rows do not carry but whose parts they do (the CEX's
        Schedules C and F flag: the CPS has Schedule C, and its farm income is zero by its rows): the flag is 0 when
        every part is zero, so its chance of 0 is the chance that the first part on the CPS is zero, times the chance
        that the next is zero given that, and so on. A part the CPS does not carry is zero for every non-filer, as in
        the tax data. Returns [records, 2]."""
        k0, sh = keys.clone(), shown.clone()
        log0 = torch.zeros(len(keys), dtype=torch.float64, device=self.device)
        for q in M.COMPUTED_FLAGS[v]:
            if CPS not in M.PRESENT_ON[q]:
                continue
            j = self.slot[q]
            k0[:, j] = 0
            r, _ = self.cps_call(k0, years, sh, True, [j], net=net)
            log0 = log0 + r[j]
            sh[j] = True
        p0 = log0.exp()
        return torch.stack([p0, 1 - p0], 1)

    @torch.no_grad()
    def log_not_filing(self, net=None):
        """log P_CPS(not filing) at each CPS year, as a 1D tensor indexed by year index (NaN for non-CPS years)."""
        out = torch.full((len(M.YEARS),), math.nan, dtype=torch.float64, device=self.device)
        yis = torch.tensor([M.YEARS.index(y) for y in CPS_YEARS], dtype=torch.long, device=self.device)
        keys = torch.zeros(len(yis), len(P), dtype=torch.long, device=self.device)
        r, _ = self.cps_call(keys, yis, torch.zeros(len(P), dtype=torch.bool, device=self.device),
                             False, [self.j_filer], net=net)
        out[yis] = r[self.j_filer]
        return out

    def tax_side_mixed(self, s, vals, rows, given, items, zcodes=None, z0_logw=None, net=None, cps_net=None, lnf0=None, nf_z0=None):
        """The tax side for records rows (positions among survey s's records) with values vals: filers only on the CPS;
        elsewhere filers and non-filers mixed in proportion to the tax data's expected units of each kind like the
        record. Returns {item: [records, bands]}, the filers' share [records], and for z0 alone (given empty) the
        distinct z0 and their log weights by group, and the non-filers' first part (see nonfiler_side) by CPS year and
        z0, as codes and logs. The draws pass these back as z0_logw (with zcodes, the codes of the distinct z0) and
        nf_z0."""
        cols = self.jz + [self.slot[g] for g in given]
        keys, inv = self.unique_keys(vals, cols)
        if z0_logw is None:
            fp, w0, logp = self.tax_side(keys, given, items, net=net)
        else:
            zi = torch.searchsorted(zcodes, self.z0_code(keys))
            assert bool((zcodes[zi] == self.z0_code(keys)).all()), 'a z0 not among the survey\'s'
            fp, w0, logp = self.tax_side(keys, given, items, z0_logw[zi])
        if s == CPS:
            return {v: x[inv] for v, x in fp.items()}, torch.ones(len(vals), dtype=torch.float64, device=self.device), \
                (keys, w0, None)
        # Rows with any non-CPS given item > 0 have logq = -inf -> share = 1.0 (exact): skip nonfiler_side on them and
        # deduplicate the remaining rows only on (cps_year, z0, CPS-present given items).
        cps_given = [g for g in given if CPS in M.PRESENT_ON[g]]
        non_cps_given = [g for g in given if CPS not in M.PRESENT_ON[g]]
        for g in non_cps_given:
            assert not (g in M.COMPUTED_FLAGS and any(CPS in M.PRESENT_ON[q] for q in M.COMPUTED_FLAGS[g])), \
                f'{g}: a given presence flag whose parts the CPS carries is not handled on the non-filers\' side'
        share = torch.ones(len(vals), dtype=torch.float64, device=self.device)
        f = {v: fp[v][inv].clone() for v in items}
        keep_nf = (vals[:, [C + self.slot[g] for g in non_cps_given]] <= 0).all(1) if non_cps_given else None
        nf = None
        if keep_nf is None or bool(keep_nf.any()):
            sel = slice(None) if keep_nf is None else keep_nf
            cy = self.cps_year[s][rows[sel]]
            cps_cols = self.jz + [self.slot[g] for g in cps_given]
            sub = torch.cat([cy[:, None], vals[sel][:, [C + j for j in cps_cols]].clamp(min=-1)], 1)
            u, inv2 = torch.unique(sub, dim=0, return_inverse=True)
            k2 = torch.zeros(len(u), len(P), dtype=torch.long, device=self.device)
            k2[:, cps_cols] = u[:, 1:]
            code2 = u[:, 0] * self.z0_stride + self.z0_code(k2)
            nf_net = net if cps_net is None else cps_net
            if nf_z0 is None:
                fn, logq = self.nonfiler_side(k2, u[:, 0], cps_given, items, net=nf_net)
                nf = (code2, logq) if not given else None
                if nf is not None:
                    assert bool((code2[1:] > code2[:-1]).all()), 'the CPS years and z0 are not in the order of their codes'
            else:
                ci = torch.searchsorted(nf_z0[0], code2)
                assert bool((nf_z0[0][ci] == code2).all()), 'a CPS year and z0 not among the survey\'s'
                fn, logq = self.nonfiler_side(k2, u[:, 0], cps_given, items, net=nf_net, z0_logq=nf_z0[1][ci])
            lnf0 = self.lnf0 if lnf0 is None else lnf0
            lnf = lnf0[u[:, 0]]
            a = self.log_f[s][rows[sel]] + logp[inv[sel]]
            b = self.log_n[s][rows[sel]] + (logq - lnf)[inv2]
            sh_sel = torch.sigmoid(a - b)
            share[sel] = sh_sel
            for v in items:
                f[v][sel] = sh_sel[:, None] * fp[v][inv[sel]] + (1 - sh_sel)[:, None] * fn[v][inv2]
        return f, share, (keys, w0, nf)

    def unique_keys(self, vals, cols):
        """The distinct rows of vals on the given predicted columns: a [distinct, predicted] tensor holding only those
        columns, and each row's index among them."""
        u, inv = torch.unique(vals[:, [C + j for j in cols]], dim=0, return_inverse=True)
        keys = torch.zeros(len(u), len(P), dtype=torch.long, device=self.device)
        keys[:, cols] = u
        return keys, inv

    # ---- Totals with a drawn part ----

    def _median_table(self, s, v, years, edges, growth):
        """Table [years, bands] of dollar medians for variable v on survey s (or grown PUF-year medians if empty)."""
        tab = torch.zeros(len(M.YEARS), M.N_CHOICES[v], dtype=torch.float64)
        puf_med = [b['median'] for b in edges[f'puf/{common.PUF_YEAR}/{v}']['bands']]
        for y in years:
            fp, fn = growth[str(y)].get(v, (1.0, 1.0))
            for b in edges[f'{s}/{y}/{v}']['bands'][1:]:
                k = b['band']
                m = b['median'] if b['records'] else (None if puf_med[k] is None else
                                                      puf_med[k] * (fp if puf_med[k] > 0 else fn))
                tab[M.YEARS.index(y), k] = 0.0 if m is None else m
        return tab.to(self.device)

    def _cut_points(self, s, v, years, edges):
        """Per-year (negative cuts, positive cuts) tensors for variable v on survey s."""
        return {M.YEARS.index(y): (
            torch.tensor(edges[f'{s}/{y}/{v}']['negative']['cuts'], dtype=torch.float64, device=self.device),
            torch.tensor(edges[f'{s}/{y}/{v}'].get('positive', {}).get('cuts', []), dtype=torch.float64, device=self.device))
            for y in years}

    def totals_setup(self):
        """The computed totals each survey carries that have a part with a form there (on the CPS: dividends, Schedules
        C and F, and business income). Each is recomputed after each draw from its parts' bands read as dollars: the
        survey year's median in the band, or, if the survey year has no record in it, the PUF-year median grown to the
        year. The signed sum is cut on the survey year's cut points of the total."""
        edges, growth = common.edges(), common.meta()['growth_factors']
        self.totals, self.tot_dollars, self.cuts = {}, {}, {}
        formed = {s: {v for ss, v in KEYS if ss == s} for s in SURVEYS}
        for s in SURVEYS:
            years = sorted(int(y) for y in np.unique(self.years[s]))
            tots = {t: p for t, p in M.COMPUTED.items() if s in M.PRESENT_ON[t] and t not in formed[s]
                    and set(p) & formed[s] and all(s in M.PRESENT_ON[q] for q in p)}
            if not tots:
                continue
            self.totals[s] = tots
            for part in sorted({q for p in tots.values() for q in p}):
                self.tot_dollars[(s, part)] = self._median_table(s, part, years, edges, growth)
            for t in tots:
                self.cuts[(s, t)] = self._cut_points(s, t, years, edges)

    def recompute_totals(self, ii, s):
        """Recomputes the totals of survey s's records ii (indices into the training records) from their parts' bands.
        A total with a missing part stays missing (-1)."""
        v = self.tr['values']
        yr = v[ii, 1]
        for t, parts in self.totals[s].items():
            pb = {q: v[ii, C + P.index(q)] for q in parts}
            missing = torch.zeros(len(ii), dtype=torch.bool, device=self.device)
            for b in pb.values():
                missing |= b < 0
            x = sum(sg * self.tot_dollars[(s, q)][yr, pb[q].clamp(min=0)] for q, sg in parts.items())
            band = self.cut_on(x, yr, self.cuts[(s, t)], M.BAND_LAYOUT[t]['first_positive'])
            v[ii, C + P.index(t)] = torch.where(missing, torch.full_like(band, -1), band)

    def cut_on(self, x, yr, cuts, fp):
        """The bands of dollar amounts x, each on the cut points of its record's survey year (yr, indices into YEARS):
        cuts is {year index: (negative cuts, positive cuts)} and fp the first positive band."""
        band = torch.zeros(len(x), dtype=torch.long, device=self.device)
        for y in torch.unique(yr).tolist():
            neg, pos = cuts[y]
            m = yr == y
            xm = x[m]
            bm = torch.zeros(len(xm), dtype=torch.long, device=self.device)
            if len(neg):
                bm = torch.where(xm < 0, 1 + torch.searchsorted(neg, xm.contiguous(), side='left'), bm)
            if len(pos):
                bm = torch.where(xm > 0, fp + torch.searchsorted(pos, xm.contiguous(), side='left'), bm)
            band[m] = bm
        return band

    # ---- Parts that copy a drawn total ----

    def copies_setup(self):
        """The parts that follow a drawn total. Where an item with a form is a computed total whose parts the survey
        carries too, the survey's translation rows say how its answer splits: one part holds the same items as the
        total (it copies the total) and every other part is zero (a row with no items). On the CPS, taxable pensions
        plus taxable IRA distributions has a form; its part taxable pensions holds the same answer and the IRA part is
        zero. After each draw of the total, the copying part is cut again from the total's amount: the survey year's
        median in the total's band (or the PUF-year median grown to the year, if the year has no record in it), on the
        survey year's cut points of the part. Sets self.copies = {survey: {part: total}}."""
        edges, growth = common.edges(), common.meta()['growth_factors']
        self.copies, self.copy_dollars, self.copy_cuts = COPIES, {}, {}
        for (s, p), t in [((s, p), t) for s, cp in COPIES.items() for p, t in cp.items()]:
            years = sorted(int(y) for y in np.unique(self.years[s]))
            self.copy_dollars[(s, t)] = self._median_table(s, t, years, edges, growth)
            self.copy_cuts[(s, p)] = self._cut_points(s, p, years, edges)
            common.say(f'  reporting forms {s} {t}: its part {p} copies it after each draw; '
                       f'{", ".join(q for q in M.COMPUTED[t] if q != p)} zero by the survey\'s rows')

    def recompute_copies(self, ii, s, t):
        """Cuts again the parts of survey s's records ii that copy the total t, from the total's drawn bands."""
        v = self.tr['values']
        yr = v[ii, 1]
        for p, tt in self.copies.get(s, {}).items():
            if tt != t:
                continue
            tb = v[ii, C + P.index(t)]
            x = self.copy_dollars[(s, t)][yr, tb.clamp(min=0)]
            band = self.cut_on(x, yr, self.copy_cuts[(s, p)], M.BAND_LAYOUT[p]['first_positive'])
            v[ii, C + P.index(p)] = torch.where(tb < 0, torch.full_like(band, -1), band)

    # ---- W: the survey-only items, from the network under the survey's label ----

    @torch.no_grad()
    def survey_ratio(self, s, v, ii):
        """For survey records ii (indices into the training records): the log of W for each band of item v, the
        network's chance of the band under the survey's label with every other slot shown, less the same with the
        survey's own slots (its survey-only items) hidden as well. Totals with v as a part, a part that copies v (the
        CPS's taxable pensions, when v is taxable pensions plus IRA distributions), and the earnings split code (made
        from the reported earnings), are hidden in both."""
        assert self._eval_synced, 'bfloat16 evaluation copies must be synced in refit before survey_ratio'
        slots = M.SOURCE_SLOTS[s]
        pred = M.predicted_of(slots)
        jv = pred.index(self.slot[v])
        owned = torch.tensor([M.OWNED_BY.get(P[j]) == s for j in pred], device=self.device)
        also = torch.tensor([(P[j] in self.totals.get(s, {}) and v in self.totals[s][P[j]]) or P[j] == 'earn_split'
                             or self.copies.get(s, {}).get(P[j]) == v for j in pred], device=self.device)
        chunk = M.safe_chunk(len(slots))
        j_target = self.slot[v]
        ev = self.net_eval
        out = []
        for a in range(0, len(ii), chunk):
            vals = self.tr['values'][ii[a:a + chunk]][:, M.slot_tensor(slots, self.device)]
            present = vals[:, C:] >= 0
            h1 = (also[None, :] & present).clone()
            h1[:, jv] = True
            h2 = (h1 | owned[None, :]) & present
            lps = []
            for h in (h1, h2):
                vv, hh = M.gate_shares(vals, h, slots)
                last_h = ev.last_layer(vv, hh, slots, no_pad=not bool((vv < 0).any()))
                lps.append(ev.head_log_probs(last_h, slots, [j_target])[j_target].double())
            out.append(lps[0] - lps[1])
        return torch.cat(out)

    # ---- Each pass ----

    def active(self, key, withheld=False):
        """The records fitted for a row this pass: those in a year with the form whose answer is known (not withheld),
        and on the CPS only those whose filing flag is 1 this pass. With withheld, the records drawn: the same and
        those whose answer the survey withheld."""
        s = key[0]
        act = self.form_year[key] & (self.known[key] | withheld)
        if s == CPS:
            act = act & (self.tr['values'][self.recs[s], C + self.j_filer] == 1)
        return act

    @torch.no_grad()
    def refit(self, epoch):
        """The tax side, the fit and the draws for every survey and item, then the logs."""
        self.model.eval()
        if self.use_bf16:
            M.sync_bf16_encoder(self.tax_eval, self.tax_model)
            M.sync_bf16_encoder(self.net_eval, self.model)
            self._eval_synced = True
        tf32 = torch.backends.cuda.matmul.allow_tf32
        torch.backends.cuda.matmul.allow_tf32 = True       # 32-bit output heads use TensorFloat-32; encoders use bfloat16
        last = epoch == common.PASSES
        # Exclude cuDNN SDPA during variable-batch-size refit queries: cuDNN builds a slow per-(B, L) plan on every
        # new batch size, whereas Flash/MemEfficient SDPA runs in ~1-3ms with zero per-shape overhead.
        sdp_ctx = sdpa_kernel([SDPBackend.FLASH_ATTENTION, SDPBackend.EFFICIENT_ATTENTION, SDPBackend.MATH]) \
            if self.use_bf16 else nullcontext()
        try:
            with sdp_ctx:
                self.lnf0 = self.log_not_filing()
                lnf0_trained = self.log_not_filing(net=self.net_eval)
                for s in SURVEYS:
                    keys_s = [k for k in KEYS if k[0] == s]
                    items = [k[1] for k in keys_s]
                    # 0. On the CPS, the rows not filing this pass carry their answers as reported.
                    if s == CPS:
                        nf = self.tr['values'][self.recs[s], C + self.j_filer] == 0
                        ii = self.recs[s][nf]
                        self.tr['values'][ii[:, None], self.restore_cols[s][None, :]] = self.reported_cps[nf]
                    vals = self.tr['values'][self.recs[s]]
                    rows = torch.arange(len(vals), device=self.device)
                    # The network's answers kept for this survey's later questions (see asked).
                    self.kept, self.kept_items = {}, items
                    # 1. The tax side given z0 only.
                    fz, share_z, (zkeys, z0_logw, nf_z0) = self.tax_side_mixed(s, vals, rows, [], items)
                    fz_trained, _, _ = self.tax_side_mixed(s, vals, rows, [], items, net=self.net_eval,
                                                           cps_net=self.net_eval, lnf0=lnf0_trained)   # for the log only
                    zcodes = self.z0_code(zkeys)
                    assert bool((zcodes[1:] > zcodes[:-1]).all()), 'the distinct z0 are not in the order of their codes'
                    # 2. The fit of each item's form, given z0 only. The log notes the tax side's share holding over the
                    #    survey's records, and the filers' share of the tax data like them.
                    for key in keys_s:
                        v = key[1]
                        act = self.active(key)
                        w = self.weight[s]
                        self.side_log.append({'pass': epoch, 'survey': s, 'item': v,
                                              'tax side holding at the survey records\' z0 (%)':
                                                  100 * float((w * act * (1 - fz[v][:, 0])).sum() / (w * act).sum()),
                                              'trained network\'s own tax side (%)':
                                                  100 * float((w * act * (1 - fz_trained[v][:, 0])).sum() / (w * act).sum()),
                                              'filers\' share of the tax data like the records (%)':
                                                  100 * float((w * act * share_z).sum() / (w * act).sum())})
                        with torch.enable_grad():
                            self.fit(key, act.nonzero().squeeze(1), fz[v][act], epoch)
                    # 3. The draws, items in turn, each given z0 and the current amounts of the others.
                    for key in keys_s:
                        self.draw_item(key, items, epoch, last, zcodes, z0_logw, nf_z0, fz[key[1]])
                    self.kept, self.kept_items = None, []
            pd.DataFrame(self.log).to_csv(os.path.join(common.MODEL, 'fill_log.csv'), index=False)
            pd.DataFrame(self.fit_log).to_csv(os.path.join(common.MODEL, 'form_fits.csv'), index=False)
            pd.DataFrame(self.side_log).to_csv(os.path.join(common.MODEL, 'tax_side_log.csv'), index=False)
            common.say(f'  pass {epoch} forms: ' + ' | '.join(
                (f"{r['survey']} {r['item']} half report at ${r['half report at ($)']:,.0f}, c1 {r['c1']:.3f}"
                 if math.isfinite(r['c1']) else f"{r['survey']} {r['item']} a holder reports "
                 f"{r['yes-or-no item: a holder reports, age 35-44 with $50,000 of wages (%)']:.1f}%")
                + (f", loss shift {r['loss shift']:.2f} ({r['start kept']})" if math.isfinite(r['loss shift'])
                   else f" ({r['start kept']})")
                for r in self.fit_log[-len(KEYS):]) + ' || draws: ' + ' | '.join(
                f"{r['survey']} {r['item']} {r['zero-reporters drawn holding (%)']:.2f}%" for r in self.log[-len(KEYS):]))
        finally:
            self.kept, self.kept_items = None, []
            if self.use_bf16:
                self._eval_synced = False
            torch.backends.cuda.matmul.allow_tf32 = tf32
            self.model.train()

    def draw_item(self, key, items, epoch, last, zcodes, z0_logw, nf_z0, fz):
        """Draws the item's amount for every active record whose amount is uncertain: the zero-reporters, the records
        whose answer the survey withheld, and with term 2 every reporter. Writes the draws into the training values,
        recomputes the totals that have the item as a part, and adds the item's line to the log. fz is the tax side
        given z0 alone, used only in the log."""
        s, v = key
        rep, act = self.rep[key], self.active(key)
        uncertain = self.active(key, withheld=True) & ((rep <= 0) | (self.T[key] is not None))
        R = uncertain.nonzero().squeeze(1)
        ii = self.recs[s][R]
        others = [u for u in items if u != v]
        # f: the tax side given z0 and the other items' current amounts.
        f, share, _ = self.tax_side_mixed(s, self.tr['values'][ii], R, others, [v], zcodes, z0_logw, nf_z0=nf_z0)
        fv = f[v]
        # g: the fitted form applied to each record's answer; W: the survey-only items, under the survey's label.
        logg = self.answer_chance(key, self.theta[key], self.k[key], rep[R], R)
        logW = self.survey_ratio(s, v, ii).clamp(-30, 30)
        post = torch.softmax(torch.log(fv.clamp(min=1e-300)) + logg + logW, 1)
        draw = torch.multinomial(post.float(), 1, generator=self.gen).squeeze(1)
        self.tr['values'][ii, C + self.slot[v]] = draw
        if s in self.totals and any(v in p for p in self.totals[s].values()):
            self.recompute_totals(ii, s)
        if v in self.copies.get(s, {}).values():
            self.recompute_copies(ii, s, v)
        # The log: who is drawn as a hidden holder, and how much they hold.
        w = self.weight[s]
        wr, zr, d = w[R], (rep[R] == 0).double(), self.dollars[v]
        cur = self.tr['values'][self.recs[s], C + self.slot[v]]
        wavg = lambda x, m: float((wr * m * x).sum() / (wr * m).sum().clamp(min=1e-30))
        row = {'pass': epoch, 'survey': s, 'item': v,
               'reporting (%)': 100 * float((w * (act & (rep != 0))).sum() / (w * act).sum()),
               'holding after the draw (%)': 100 * float((w * (act & (cur != 0))).sum() / (w * act).sum()),
               'zero-reporters drawn holding (%)': 100 * wavg((draw != 0).double(), zr),
               'zero-reporters holding, expected (%)': 100 * wavg(1 - post[:, 0], zr),
               'zero-reporters holding, from f given z0 x g (%)':
                   100 * wavg(1 - torch.softmax(torch.log(fz[R].clamp(min=1e-300)) + logg, 1)[:, 0], zr),
               'hidden holders drawn (millions)': float((wr * zr * (draw != 0)).sum()) / 1e6,
               'hidden dollars drawn ($bn, PUF-year dollars)': float((wr * zr * d[draw]).sum()) / 1e9,
               'tax side holding at zero-reporters (%)': 100 * wavg(1 - fv[:, 0], zr),
               'filers\' share at zero-reporters (%)': 100 * wavg(share, zr),
               'mean W at zero, zero-reporters': wavg(logW[:, 0].exp(), zr)}
        # The withheld answers (the withheld-answer form): how many, the tax side's chance of a loss at them (given z0
        # and the other items), and the losses drawn.
        wh = (rep[R] < 0).double()
        loss = (d < 0).double()
        row.update({'withheld answers drawn (millions)': float((wr * wh).sum()) / 1e6,
                    'withheld: tax side holding a loss (%)': 100 * wavg(fv @ loss, wh) if bool(wh.any()) else float('nan'),
                    'withheld: drawn a loss (%)': 100 * wavg(loss[draw], wh) if bool(wh.any()) else float('nan'),
                    'withheld: loss dollars drawn ($bn, PUF-year dollars)': float((wr * wh * d[draw]).sum()) / 1e9})
        self.log.append(row)
        if last:
            pd.DataFrame({'record_id': self.ids[s][R.cpu().numpy()], 'year': self.years[s][R.cpu().numpy()],
                          'weight': wr.cpu().numpy(), 'reported_band': rep[R].cpu().numpy(),
                          'chance_holding': (1 - post[:, 0]).cpu().numpy(), 'expected_dollars': (post @ d).cpu().numpy(),
                          'drawn_band': draw.cpu().numpy(), 'tax_side_holding': (1 - fv[:, 0]).cpu().numpy(),
                          'filers_share': share.cpu().numpy()}) \
                .to_parquet(os.path.join(common.MODEL, f'posterior_{s}_{v}.parquet'))
            torch.save({'record_id': torch.tensor(self.ids[s][R.cpu().numpy()]), 'chances': post.float().cpu()},
                       os.path.join(common.MODEL, f'chances_{s}_{v}.pt'))


_MAP = {}


def _puf_map(v):
    """The PUF map's records of one variable: each real PUF amount with its band and weight; a band with no real
    record keeps its one filled amount."""
    if not _MAP:
        m = pd.read_parquet(f'{common.MAPS}/map_puf_{common.PUF_YEAR}.parquet')
        for name, g in m.groupby('variable'):
            if name in MAPPED:
                real = g[~g['filled'].to_numpy(bool)]
                _MAP[name] = pd.concat([real, g[g['filled'].to_numpy(bool) & ~g['band'].isin(set(real['band']))]])
    return _MAP[v]
