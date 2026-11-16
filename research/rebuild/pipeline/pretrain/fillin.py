"""Survey items translated by stated reporting forms, during training (train.py).

Some survey units report an amount that differs from what their tax return would show; most often a holder reports
zero. For each survey item with a reporting form (settings "translation", reporting_form), the item's slot on the
survey's rows holds the amount on the tax data's definition, which is never observed and is drawn during training. What
the survey reported is kept aside and enters only through the form. At the start of each pass from fill_from_pass on,
refit does three things for every survey and item:

1. The tax side. For each survey record, the network's distribution of the item among filers with the record's
   taken-as-right variables (z0: married, dependents, age range, wages), asked under the PUF's label.
2. The fit. The form's parameters are chosen to maximize the exact likelihood of what the survey records answered,
   given that distribution: for each record, the sum over the item's bands of (the tax side's chance of the band) x
   (the form's chance that a holder of that band gives the record's answer), logged and weighted by survey weight.
3. The draw. Each record's amount is drawn from (the tax side given z0 and the record's current amounts of the other
   items with a form) x (the form's chance of the record's answer) x W (how much more likely the record's survey-only
   items are at that amount than for a typical record like it, from the network under the survey's label). Items are
   drawn in turn, each given the current draws of the others. Each batch of the pass trains on the draws.

The form (FRAMEWORK.md, section 5): term 1, the chance a holder of d dollars reports any amount,
logistic(a + c1 x ln|d| + shifts by age range and wages); term 2, a reporter reports k x d (k fixed, or fit over a grid).
A unit with none reports none. The PUF's AGI group label is always shown to the network on PUF records, so the tax side
for a record is a mix over the 12 groups: each group's share of returns times the network's chance, within the group,
of the record's z0 (and given amounts), as a chain of one slot at a time.

Writes to the model folder: fill_log.csv (the draws, each pass), form_fits.csv (the fitted parameters, each pass),
tax_side_<survey>_pass<n>.pt (the tax side for every distinct z0 of the survey's records, at some passes) and
posterior_<survey>_<item>.parquet (each drawn record's chances at the last pass). The method is in
/nfs/roberts/scratch/pi_nrs36/jar335/rebuild/explore/2026-11-16/translation_framework/FRAMEWORK.md.

Not built yet: the non-filers in the tax side (it is the PUF's filers only); rows matched against another variable
(rank_against); computed totals with a part that has a form; other shared items taken as right in the tax side's
conditions (only z0 and the items with a form); and survey years whose dollars differ from the PUF year's (the curve
reads each band's amount in PUF-year dollars).
"""
import math
import os

import numpy as np
import pandas as pd
import torch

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
K_ALL = np.round(np.arange(0.50, 1.5001, 0.01), 2)      # the dollar factors k may take when it is fit
K_COARSE = np.round(np.arange(0.50, 1.5001, 0.05), 2)   # tried first; then every 0.01 within 0.04 of the best
SAVE_TAX_SIDE = {3, 5, 10, 20, 40, 60}                  # passes at which the tax side is saved (and the last)
for _k in KEYS:
    assert _k[1] in M.AMOUNTS and 'puf' in M.PRESENT_ON[_k[1]], f'{_k}: a form needs an amount the PUF has'
    for _t, _parts in M.COMPUTED.items():
        assert not (_k[1] in _parts and _k[0] in M.PRESENT_ON[_t]), f'{_k}: a total with a part that has a form'


def shift_names(row):
    """The names of the form's shift parameters, in order."""
    out = []
    for s in row['reporting_form']['zero_chance'].get('shifts', []):
        if s == 'age_range':
            out += [f'age range {k}' for k in range(ADULT) if k != AGE_BASE]
        elif s == 'wages':
            out += ['no wages', 'ln(wages / $50,000)']
    return out


class ReportingForms:
    """The reporting forms of the training records. tr holds them as tensors (train.py's encode), train_rows as rows
    of the training table, gen is the random generator for the draws."""

    def __init__(self, model, tr, train_rows, gen):
        self.model, self.tr, self.gen = model, tr, gen
        self.device = device = tr['values'].device
        self.slot = {v: P.index(v) for v in P}
        self.jz = [P.index(v) for v in Z0]
        self.j_label = P.index(LABEL)
        self.puf_present = torch.tensor(['puf' in M.PRESENT_ON[v] for v in P], device=device)
        self.chunk = M.safe_chunk(len(M.SOURCE_SLOTS['puf']))
        # The code of a z0: one number per combination of married, dependents, age range and wage band.
        self.z0_mult = torch.tensor([M.N_CHOICES['n_dep'] * M.N_CHOICES['age_range'] * M.N_CHOICES['wages'],
                                     M.N_CHOICES['age_range'] * M.N_CHOICES['wages'], M.N_CHOICES['wages'], 1],
                                    device=device)
        # 1. Each band's amount in PUF-year dollars (the weighted mean of the real PUF amounts in it), for the form's
        #    curve, the wage shift and the logs.
        rep = qgroups.rep_maps()
        self.dollars = {}
        for v in set(MAPPED) | {'wages'}:
            d = rep[v].set_index('band')['value'].reindex(range(M.N_CHOICES[v])).to_numpy(float)
            assert not np.isnan(d).any(), f'{v}: a band with no amount in the PUF map'
            self.dollars[v] = torch.tensor(d, dtype=torch.float64, device=device)
        # 2. The PUF's share of returns in each AGI group: the prior over the label when the tax side is asked given z0.
        puf = train_rows[(train_rows['source'] == 'puf').to_numpy()]
        pw = puf.groupby(LABEL)['weight'].sum().reindex(range(N_GROUPS), fill_value=0.0).to_numpy(float)
        assert (pw > 0).all(), 'an AGI group with no PUF return'
        self.log_prior = torch.tensor(np.log(pw / pw.sum()), dtype=torch.float64, device=device)
        # 3. Each survey's training records, their survey weights and record ids.
        self.recs, self.weight, self.ids = {}, {}, {}
        for s in SURVEYS:
            self.recs[s] = tr[s].nonzero().squeeze(1)
            sel = (train_rows['source'] == s).to_numpy()
            self.weight[s] = torch.tensor(train_rows.loc[sel, 'weight'].to_numpy(float), device=device)
            self.ids[s] = train_rows.loc[sel, 'record_id'].to_numpy()
        # 4. For each row: the records in a year with the form, what each reported, the form's shift variables, its
        #    dollar factor (and term 2 as chances over bands), and the parameters (a, c1, shifts) to start from: half
        #    of holders report at $100.
        self.active, self.rep, self.X, self.theta, self.k, self.T, self.shifts = {}, {}, {}, {}, {}, {}, {}
        for key in KEYS:
            s, v = key
            yr = train_rows.loc[(train_rows['source'] == s).to_numpy(), 'year'].to_numpy()
            self.active[key] = torch.tensor([TR.has_form(ROW[key], int(y)) for y in yr], device=device)
            self.rep[key] = tr['rep_band'][v][self.recs[s]]
            assert bool((self.rep[key][self.active[key]] >= 0).all()), f'{key}: a missing answer in a year with the form'
            self.X[key] = self.shift_variables(key)
            self.shifts[key] = shift_names(ROW[key])
            self.theta[key] = torch.tensor([-math.log(100.0), 1.0] + [0.0] * len(self.shifts[key]),
                                           dtype=torch.float64, device=device)
            k, fit_k = TR.form_scale(ROW[key])
            self.k[key] = k
            self.T[key] = {float(kk): self.scale_matrix(v, float(kk)) for kk in (K_ALL if fit_k else [k])} \
                if (fit_k or k != 1.0) else None
        self.log, self.fit_log, self.side_log = [], [], []
        for s in SURVEYS:
            common.say(f'  reporting forms {s}: {len(self.recs[s]):,} training records; '
                       + ', '.join(f'{v} (zero-reporters {int((self.active[(s, v)] & (self.rep[(s, v)] == 0)).sum()):,}, '
                                   f'shifts {self.shifts[(s, v)]}, k {self.k[(s, v)]}'
                                   f'{" fit" if TR.form_scale(ROW[(s, v)])[1] else ""})' for ss, v in KEYS if ss == s))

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
                act = self.active[key]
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
        """The log-odds that a holder reports, for records idx and every band [records, bands]."""
        L = torch.log(self.dollars[key[1]].abs().clamp(min=1.0))
        return theta[0] + theta[1] * L[None, :] + (self.X[key][idx] @ theta[2:])[:, None]

    def answer_chance(self, key, theta, k, rep, idx):
        """The log of g for records idx: the chance that a unit with each band gives the record's answer rep
        [records, bands]. A unit with none answers none. A holder answers none with chance 1 - rho; otherwise it
        reports, and its answer falls in band r with chance T[b, r] (with k = 1, r = b)."""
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
        return torch.where((rep == 0)[:, None], g_zero, g_amt)

    def fit(self, key, f, epoch):
        """Fits the form's parameters for a row by maximum likelihood: the weighted sum over the active records of
        log(sum over bands of f x g). f is the tax side given z0 [active records, bands]. With k fit, k is chosen over
        a grid (steps of 0.05, then 0.01 within 0.04 of the best), with term 1 fit for each k."""
        act = self.active[key].nonzero().squeeze(1)
        rep, w = self.rep[key][act], self.weight[key[0]][act]
        logf = torch.log(f.clamp(min=1e-300))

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
                loss = -(w * ll).sum() / w.sum()
                loss.backward()
                return loss
            opt.step(closure)
            with torch.no_grad():
                ll = torch.logsumexp(logf + self.answer_chance(key, th, k, rep, act), 1)
                out = float((w * ll).sum() / w.sum())
                return (th.detach(), out) if math.isfinite(out) else (theta0, -math.inf)

        k0, fit_k = TR.form_scale(ROW[key])
        if not fit_k:
            th, ll = run(k0, self.theta[key])
            n_tried = 1
        else:
            best, tried = None, {}
            for step in ('coarse', 'fine'):
                grid = K_COARSE if step == 'coarse' else K_ALL[np.abs(K_ALL - best[0]) <= 0.0401]
                for kk in grid:
                    kk = float(kk)
                    if kk in tried:
                        continue
                    th_k, ll_k = run(kk, self.theta[key])
                    tried[kk] = ll_k
                    if best is None or ll_k > best[2]:
                        best = (kk, th_k, ll_k)
            k0, th, ll = best
            assert math.isfinite(ll), f'{key}: no dollar factor between 0.5 and 1.5 can give every answer'
            n_tried = len(tried)
        self.theta[key], self.k[key] = th, k0
        row = {'pass': epoch, 'survey': key[0], 'item': key[1], 'log-likelihood per unit': ll, 'k': k0,
               'k values tried': n_tried, 'a': float(th[0]), 'c1': float(th[1]),
               'half report at ($)': float(math.exp(-th[0] / th[1])),
               **{n: float(x) for n, x in zip(self.shifts[key], th[2:])}}
        self.fit_log.append(row)
        return row

    # ---- The tax side: the network under the PUF's label, mixed over the AGI groups ----

    def puf_rows(self, keys, shown):
        """Records as the PUF would see them: the PUF label and year, the slots in shown (a mask over the predicted
        slots) shown with the values in keys [records, predicted], every other PUF slot hidden, slots the PUF lacks
        absent. One copy of each record for each AGI group, with the label set to the group."""
        n = len(keys)
        v = torch.zeros(n, C + len(P), dtype=torch.long, device=self.device)
        v[:, 0], v[:, 1] = M.SOURCES.index('puf'), M.YEARS.index(common.PUF_YEAR)
        v[:, C:] = torch.where(self.puf_present[None, :], keys.clamp(min=0), torch.full_like(keys, -1))
        hid = (self.puf_present & ~shown)[None, :].expand(n, -1).clone()
        hid[:, self.j_label] = False
        v, hid = v.repeat_interleave(N_GROUPS, 0), hid.repeat_interleave(N_GROUPS, 0)
        v[:, C + self.j_label] = torch.arange(N_GROUPS, device=self.device).repeat(n)
        return M.share_presence(v, hid)

    @torch.no_grad()
    def puf_call(self, keys, shown, read, full=()):
        """Runs the network under the PUF label for each record and AGI group. For each slot in read, the log of the
        chance of the record's own value [records, groups]; for each slot in full, the logs of the chances of every
        value [records, groups, values]."""
        n = len(keys)
        out = {j: [] for j in read}
        out_full = {j: [] for j in full}
        step = max(1, self.chunk // N_GROUPS)
        for a in range(0, n, step):
            kk = keys[a:a + step]
            v, hid = self.puf_rows(kk, shown)
            lp = M.log_probs_as(self.model, v, hid, 'puf')
            m = len(kk)
            for j in read:
                val = kk[:, j].clamp(min=0).repeat_interleave(N_GROUPS)
                out[j].append(lp(j).gather(1, val[:, None]).squeeze(1).double().view(m, N_GROUPS))
            for j in full:
                out_full[j].append(lp(j)[:, :M.N_CHOICES[P[j]]].double().view(m, N_GROUPS, -1))
        return {j: torch.cat(x) for j, x in out.items()}, {j: torch.cat(x) for j, x in out_full.items()}

    def z0_code(self, keys):
        return (keys[:, self.jz].clamp(min=0) * self.z0_mult).sum(1)

    def tax_side(self, keys, given, items, z0_logw=None):
        """For records with values keys [records, predicted]: the tax side's distribution of each item in items given
        z0 and the slots in given (in order), mixed over the AGI groups. P(group | z0, given) is proportional to the
        group's share of returns times the network's chances, within the group, of the record's z0 and then of each
        given value, one slot at a time. z0_logw, if given, holds the first part (the log of the group's share times
        the chance of z0) for each record. Returns {item: [records, bands]} and the log weight of each group given z0
        alone [records, groups]."""
        shown = torch.zeros(len(P), dtype=torch.bool, device=self.device)
        if z0_logw is None:
            logw = self.log_prior[None, :].expand(len(keys), -1).clone()
            for j in self.jz:
                r, _ = self.puf_call(keys, shown, [j])
                logw = logw + r[j]
                shown = shown.clone()
                shown[j] = True
        else:
            logw = z0_logw.clone()
            shown[self.jz] = True
        w0 = logw.clone()
        for g in given:
            j = self.slot[g]
            r, _ = self.puf_call(keys, shown, [j])
            logw = logw + r[j]
            shown = shown.clone()
            shown[j] = True
        _, full = self.puf_call(keys, shown, [], [self.slot[v] for v in items])
        pg = torch.softmax(logw, 1)
        return {v: (pg[:, :, None] * full[self.slot[v]].exp()).sum(1) for v in items}, w0

    def unique_keys(self, vals, cols):
        """The distinct rows of vals on the given predicted columns: a [distinct, predicted] tensor holding only those
        columns, and each row's index among them."""
        u, inv = torch.unique(vals[:, [C + j for j in cols]], dim=0, return_inverse=True)
        keys = torch.zeros(len(u), len(P), dtype=torch.long, device=self.device)
        keys[:, cols] = u
        return keys, inv

    # ---- W: the survey-only items, from the network under the survey's label ----

    @torch.no_grad()
    def survey_ratio(self, s, v, ii):
        """For survey records ii (indices into the training records): the log of W for each band of item v, the
        network's chance of the band under the survey's label with every other slot shown, less the same with the
        survey's own slots (its survey-only items) hidden as well."""
        slots = M.SOURCE_SLOTS[s]
        pred = M.predicted_of(slots)
        jv = pred.index(self.slot[v])
        owned = torch.tensor([M.OWNED_BY.get(P[j]) == s for j in pred], device=self.device)
        chunk = M.safe_chunk(len(slots))
        out = []
        for a in range(0, len(ii), chunk):
            vals = self.tr['values'][ii[a:a + chunk]][:, M.slot_tensor(slots, self.device)]
            present = vals[:, C:] >= 0
            h1 = torch.zeros_like(present)
            h1[:, jv] = True
            h2 = (h1 | owned[None, :]) & present
            lps = []
            for h in (h1, h2):
                vv, hh = M.gate_shares(vals, h, slots)
                lps.append(self.model(vv, hh, slots)[:, jv, :M.N_CHOICES[v]].double())
            out.append(lps[0] - lps[1])
        return torch.cat(out)

    # ---- Each pass ----

    @torch.no_grad()
    def refit(self, epoch):
        """The tax side, the fit and the draws for every survey and item, then the logs."""
        self.model.eval()
        last = epoch == common.PASSES
        for s in SURVEYS:
            keys_s = [k for k in KEYS if k[0] == s]
            items = [k[1] for k in keys_s]
            vals = self.tr['values'][self.recs[s]]
            # 1. The tax side given z0 only, once for each distinct z0 among the survey's records.
            zkeys, zinv = self.unique_keys(vals, self.jz)
            fz, z0_logw = self.tax_side(zkeys, [], items)
            if epoch in SAVE_TAX_SIDE or last:
                torch.save({'z0': zkeys[:, self.jz].cpu(), 'f': {v: x.float().cpu() for v, x in fz.items()},
                            'weight': torch.zeros(len(zkeys), dtype=torch.float64, device=self.device)
                            .index_add_(0, zinv, self.weight[s]).cpu()},
                           os.path.join(common.MODEL, f'tax_side_{s}_pass{epoch}.pt'))
            # 2. The fit of each item's form, given z0 only. The log notes the tax side's share holding over all the
            #    survey's records, and the PUF rows' own share (adults), which it should be near.
            puf = self.tr['puf']
            adult = (self.tr['values'][:, C + self.slot['age_range']] < ADULT) & puf
            for key in keys_s:
                v = key[1]
                wp = self.tr['pop_weight'].double()
                self.side_log.append({'pass': epoch, 'survey': s, 'item': v,
                                      'tax side holding at the survey records\' z0 (%)':
                                          100 * float((self.weight[s] * (1 - fz[v][zinv][:, 0])).sum() / self.weight[s].sum()),
                                      'PUF training rows holding, adult ranges (%)':
                                          100 * float((wp * adult * (self.tr['values'][:, C + self.slot[v]] != 0)).sum()
                                                      / (wp * adult).sum())})
            for key in keys_s:
                with torch.enable_grad():
                    self.fit(key, fz[key[1]][zinv[self.active[key]]], epoch)
            # 3. The draws, items in turn, each given z0 and the current amounts of the others.
            zcodes = self.z0_code(zkeys)
            assert bool((zcodes[1:] > zcodes[:-1]).all()), 'the distinct z0 are not in the order of their codes'
            for key in keys_s:
                self.draw_item(key, items, epoch, last, zcodes, z0_logw, fz[key[1]][zinv])
        pd.DataFrame(self.log).to_csv(os.path.join(common.MODEL, 'fill_log.csv'), index=False)
        pd.DataFrame(self.side_log).to_csv(os.path.join(common.MODEL, 'tax_side_log.csv'), index=False)
        pd.DataFrame(self.fit_log).to_csv(os.path.join(common.MODEL, 'form_fits.csv'), index=False)
        common.say(f'  pass {epoch} forms: ' + ' | '.join(
            f"{r['item']} k {r['k']:.2f}, half report at ${r['half report at ($)']:,.0f}, c1 {r['c1']:.3f}"
            for r in self.fit_log[-len(KEYS):]) + ' || draws: ' + ' | '.join(
            f"{r['item']} zero-reporters holding {r['zero-reporters drawn holding (%)']:.2f}%" for r in self.log[-len(KEYS):]))
        self.model.train()

    def draw_item(self, key, items, epoch, last, zcodes, z0_logw, fz):
        """Draws the item's amount for every active record whose amount is uncertain: the zero-reporters, and with
        term 2 every reporter. Writes the draws into the training values and adds the item's line to the log. fz is
        the tax side given z0 alone for every survey record, used only in the log."""
        s, v = key
        rep, act = self.rep[key], self.active[key]
        uncertain = act & ((rep == 0) | (self.T[key] is not None))
        R = uncertain.nonzero().squeeze(1)
        ii = self.recs[s][R]
        others = [u for u in items if u != v]
        # f: the tax side given z0 and the other items' current amounts.
        keys, inv = self.unique_keys(self.tr['values'][ii], self.jz + [self.slot[u] for u in others])
        zi = torch.searchsorted(zcodes, self.z0_code(keys))
        assert bool((zcodes[zi] == self.z0_code(keys)).all()), 'a z0 not among the survey\'s'
        f, _ = self.tax_side(keys, others, [v], z0_logw[zi])
        fv = f[v][inv]
        # g: the fitted form applied to each record's answer; W: the survey-only items, under the survey's label.
        logg = self.answer_chance(key, self.theta[key], self.k[key], rep[R], R)
        logW = self.survey_ratio(s, v, ii).clamp(-30, 30)
        post = torch.softmax(torch.log(fv.clamp(min=1e-300)) + logg + logW, 1)
        draw = torch.multinomial(post.float(), 1, generator=self.gen).squeeze(1)
        self.tr['values'][ii, C + self.slot[v]] = draw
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
               'zero-reporters holding, from f given z0 and the other items x g (%)':
                   100 * wavg(1 - torch.softmax(torch.log(fv.clamp(min=1e-300)) + logg, 1)[:, 0], zr),
               'hidden holders drawn (millions)': float((wr * zr * (draw != 0)).sum()) / 1e6,
               'hidden dollars drawn ($bn)': float((wr * zr * d[draw]).sum()) / 1e9,
               'hidden dollars expected ($bn)': float((wr * zr * (post @ d)).sum()) / 1e9,
               'tax side holding at zero-reporters (%)': 100 * wavg(1 - fv[:, 0], zr),
               'mean W at zero, zero-reporters': wavg(logW[:, 0].exp(), zr)}
        if self.T[key] is not None:
            nz = 1 - zr
            row['reporters drawn above their answer (%)'] = 100 * wavg((d[draw].abs() > d[rep[R].clamp(min=0)].abs()).double(), nz)
            row['reporters: drawn dollars over answered dollars'] = float((wr * nz * d[draw]).sum() / (wr * nz * d[rep[R].clamp(min=0)]).sum())
        self.log.append(row)
        if last:
            pd.DataFrame({'record_id': self.ids[s][R.cpu().numpy()], 'weight': wr.cpu().numpy(),
                          'reported_band': rep[R].cpu().numpy(), 'chance_holding': (1 - post[:, 0]).cpu().numpy(),
                          'expected_dollars': (post @ d).cpu().numpy(), 'drawn_band': draw.cpu().numpy(),
                          'tax_side_holding': (1 - fv[:, 0]).cpu().numpy()}) \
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
