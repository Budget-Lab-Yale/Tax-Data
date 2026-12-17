"""Automated survey log-odds shift at generation.

When drawing the synthetic filer batch (label='puf') for a target year other than the PUF year, shifts each adult
filer's presence/sign/category probabilities off the frozen 2015 PUF prior using multi-year survey shifts learned by
the already-trained pooled networks:

  1. Right after load_models(), build_plan() scores each configured (survey, query_var -> target_var) candidate on a
     fixed stratified reference sample of adult 2015 PUF rows across all pooled networks.
  2. For each candidate, computes the weighted between-seed reliability (ICC) of the clipped presence/sign/category
     log-odds shift from PUF_YEAR to the target year's bracketing survey waves. Noisy candidates below icc_floor are
     dropped; active candidates get alpha = cap * ICC * exp(-gap / gap_scale).
  3. Multiple active surveys covering the same target variable are averaged in proportion to alpha, with total
     effective strength alpha_eff = max(alpha) so multiple surveys never double-count.
  4. Writes gen/<run>/shift_weights.csv and returns the active shift_plan used inside Chunk.puf_step().

Does nothing when disabled, when target_year == PUF_YEAR, in real_puf mode, on non-filers, or on dependent filers
(age_range >= ADULT_RANGES). FEATURES.md, "3. Generation", describes the method.
"""
from bisect import bisect_right
import math
import os
import time

import numpy as np
import pandas as pd
import pyarrow.parquet as pq
import torch

from shared import common
from pretrain import model as M

NC = len(M.CONTEXT)
P = M.PREDICTED
IDX = {v: i for i, v in enumerate(P)}

# Slots that must stay hidden when querying a survey variable so one part of a concept does not leak into another.
# n_dep is intentionally visible when querying n_dep_ctc / n_dep_eitc (avoiding double-counting the n_dep shift),
# while n_dep itself hides n_dep_ctc and n_dep_eitc via EXTRA_HIDE.
LEAK_FAMILIES = (
    frozenset({'age_range'} | set(M.EXACT_AGES)),
    frozenset({'married', 'filing_status', 'earn_split', 'spouse_wage_share', 'spouse_se_share'}),
    frozenset({'n_dep_ctc', 'n_dep_eitc'}),
    frozenset({'dividends', 'div_pref', 'div_ord'}),
    frozenset({'sole_prop', 'farm', 'sch_cf_income', 'sch_cf_any'}),
    frozenset({'capital_gains', 'capital_gains_this_year'} | set(M.KG_PIECES)),
    frozenset({'txbl_pens_dist', 'nontxbl_pens_dist', 'txbl_ira_dist', 'txbl_pens_ira_dist'}),
    frozenset({'sch_e_income', 'k1_owner', 'rent', 'rent_loss', 'estate'}),
)
EXTRA_HIDE = {
    'n_dep': frozenset({'n_dep_ctc', 'n_dep_eitc'}),
}
ALWAYS_HIDE = frozenset({'other_agi', 'earn_split', 'spouse_wage_share', 'spouse_se_share', 'filer', 'agi_group'})
VALID_MODES = frozenset({'adult_cats', 'cats', 'presence_pos', 'presence_sign'})

_HIDE_CACHE = {}
_PRESENT_JS = {src: tuple(j for j, v in enumerate(P) if src in M.PRESENT_ON[v]) for src in M.SOURCES}


def hide_set_for(v):
    """The set of predicted slot names hidden when querying survey variable v."""
    out = _HIDE_CACHE.get(v)
    if out is None:
        s = {v} | ALWAYS_HIDE | EXTRA_HIDE.get(v, frozenset())
        for fam in LEAK_FAMILIES:
            if v in fam:
                s |= fam
        out = frozenset(s)
        _HIDE_CACHE[v] = out
    return out


def available_survey_years():
    """The sorted training years available for each source in the training table."""
    t = pq.read_table(common.TABLE, columns=['source', 'year']).to_pandas().drop_duplicates()
    return {s: sorted(int(y) for y in g['year']) for s, g in t.groupby('source')}


def year_mix_and_gap(avail, target_year):
    """The exact year or linear interpolation of bracketing waves for target_year, and weighted year gap."""
    if target_year in avail:
        return [(target_year, 1.0)], 0.0
    if target_year < avail[0]:
        return [(avail[0], 1.0)], float(avail[0] - target_year)
    if target_year > avail[-1]:
        return [(avail[-1], 1.0)], float(target_year - avail[-1])
    i = bisect_right(avail, target_year)
    y1, y2 = avail[i - 1], avail[i]
    w2 = (target_year - y1) / float(y2 - y1)
    w1 = 1.0 - w2
    gap = w1 * (target_year - y1) + w2 * (y2 - target_year)
    return [(y1, w1), (y2, w2)], gap


def _validate_candidates(candidates, avail):
    """Verify every configured candidate is a measured survey slot mapped to a drawn PUF slot."""
    tr_rows = {(r['survey'], r['variable']): r for r in common.SETTINGS.get('translation', {}).get('table', [])}
    computed_or_flag = set(M.COMPUTED) | set(M.COMPUTED_FLAGS)
    late = set(M.PUF_SHARES) | set(M.SHARED_CATEGORIES)
    for c in candidates:
        tvar, src, qvar, mode, cap = c['target'], c['survey'], c['query'], c['mode'], float(c['cap'])
        assert mode in VALID_MODES, f'survey_shift: unknown mode {mode} for {tvar}'
        assert 0.0 < cap <= 1.0, f'survey_shift: bad cap {cap} for {tvar}'
        assert tvar in IDX and 'puf' in M.PRESENT_ON[tvar], f'survey_shift: {tvar} is not a PUF slot'
        assert tvar not in computed_or_flag and tvar not in late, f'survey_shift: {tvar} is not drawn in puf_step'
        assert qvar in IDX and src in M.PRESENT_ON[qvar], f'survey_shift: {src} lacks slot {qvar}'
        assert src in avail and common.PUF_YEAR in avail[src], f'survey_shift: {src} lacks PUF year {common.PUF_YEAR}'
        if (src, qvar) in tr_rows:
            row = tr_rows[(src, qvar)]
            assert row.get('in_training', True), f'survey_shift: {src} {qvar} is excluded from training'
            assert row.get('items'), f'survey_shift: {src} {qvar} is not measured (items is empty)'


def sample_ref_puf(n_ref, seed):
    """Fixed stratified reference sample of adult PUF rows from the training table, with normalized population
    weights. Uses an isolated NumPy RNG so no PyTorch or global RNG state is touched."""
    table = M.read_table()
    puf = table[table['source'] == 'puf'].copy().reset_index(drop=True)
    del table
    rng = np.random.default_rng(int(seed))
    no_age = (puf['age_range'] == -1).to_numpy()
    if no_age.any():
        probs = puf.loc[no_age, M.AGE_PROBS].to_numpy(float)
        cdf = np.cumsum(probs, axis=1)
        u = rng.random(int(no_age.sum()))[:, None]
        puf.loc[no_age, 'age_range'] = (u > cdf).sum(axis=1).clip(0, M.AGE_RANGES - 1)
    adult = puf[puf['age_range'] < common.ADULT_RANGES].copy().reset_index(drop=True)
    grp_counts = adult['agi_group'].value_counts().sort_index()
    alloc = np.maximum(30, np.round(int(n_ref) * grp_counts / grp_counts.sum()).astype(int))
    alloc.loc[alloc.idxmax()] += int(n_ref) - int(alloc.sum())
    pieces = []
    for g, nt in alloc.items():
        sub = adult[adult['agi_group'] == g]
        nt = min(max(1, int(nt)), len(sub))
        pick = rng.choice(len(sub), size=nt, replace=False)
        ch = sub.iloc[pick].copy()
        ch['pop_w'] = ch['weight'].to_numpy(float) * (sub['weight'].sum() / ch['weight'].sum())
        pieces.append(ch)
    samp = pd.concat(pieces, ignore_index=True)
    cols = [np.zeros(len(samp), dtype=np.int64), np.zeros(len(samp), dtype=np.int64)] + \
           [samp[M.column(v)].to_numpy(np.int64) for v in P]
    vals = torch.tensor(np.column_stack(cols), dtype=torch.long)
    w = samp['pop_w'].to_numpy(float)
    return vals, w / w.sum()


@torch.no_grad()
def query_survey_probs(model, values, filled, sel, src, query_var, mix_list):
    """Query model as survey `src` for slot `query_var` on rows `sel` at PUF_YEAR and at target mix `mix_list`,
    exposing only already-filled clean shared slots present on `src`."""
    device = values.device
    n_sel = len(sel)
    sv_vals = torch.full((n_sel, len(M.SLOTS)), -1, dtype=torch.long, device=device)
    sv_vals[:, 0] = M.SOURCES.index(src)
    sv_hid = torch.ones((n_sel, len(P)), dtype=torch.bool, device=device)
    present_js = _PRESENT_JS[src]
    for j in present_js:
        sv_vals[:, NC + j] = 0
    hset = hide_set_for(query_var)
    any_vis = False
    for j in present_js:
        if P[j] in hset:
            continue
        fc = filled[sel, j] & (values[sel, NC + j] >= 0)
        if bool(fc.any()):
            any_vis = True
            sv_vals[fc, NC + j] = values[sel[fc], NC + j]
            sv_hid[fc, j] = False
    if src == 'cps':
        jf = IDX['filer']
        sv_vals[:, NC + jf] = 1
        sv_hid[:, jf] = False
    sv_vals, sv_hid = M.share_presence(sv_vals, sv_hid)
    tj = IDX[query_var]

    def eval_y(y):
        sv_vals[:, 1] = M.YEARS.index(y)
        if not any_vis:
            lp1 = M.log_probs_as(model, sv_vals[:1], sv_hid[:1], src, [tj])(tj).double().exp()
            return lp1.expand(n_sel, -1)
        chunk = M.safe_chunk(len(M.SOURCE_SLOTS[src]))
        outs = []
        for s0 in range(0, n_sel, chunk):
            s1 = min(s0 + chunk, n_sel)
            outs.append(M.log_probs_as(model, sv_vals[s0:s1], sv_hid[s0:s1], src, [tj])(tj).double().exp())
        return torch.cat(outs, dim=0)

    puf_year = int(common.PUF_YEAR)
    p15 = eval_y(puf_year)
    pt = torch.zeros_like(p15)
    for y, wy in mix_list:
        pt = pt + wy * (p15 if y == puf_year else eval_y(y))
    return p15, pt


def compute_shift_vec(p15, pt, query_var, mode, clip=3.0):
    """Collapse (p15, pt) into a clipped presence/sign/category log-odds or centered log-ratio shift vector [N, D]."""
    if mode == 'adult_cats':
        na = common.ADULT_RANGES
        q15 = p15[:, :na].clamp_min(1e-30)
        q15 = q15 / q15.sum(1, keepdim=True)
        qt = pt[:, :na].clamp_min(1e-30)
        qt = qt / qt.sum(1, keepdim=True)
        d = qt.log() - q15.log()
        d = d - d.mean(1, keepdim=True)
        return d.clamp(-clip, clip)
    if mode == 'cats':
        nc = M.N_CHOICES[query_var]
        q15 = p15[:, :nc].clamp_min(1e-30)
        q15 = q15 / q15.sum(1, keepdim=True)
        qt = pt[:, :nc].clamp_min(1e-30)
        qt = qt / qt.sum(1, keepdim=True)
        d = qt.log() - q15.log()
        d = d - d.mean(1, keepdim=True)
        return d.clamp(-clip, clip)
    if mode == 'presence_pos':
        nc = M.N_CHOICES[query_var]
        q15 = p15[:, 1:nc].sum(1).clamp(1e-7, 1.0 - 1e-7)
        qt = pt[:, 1:nc].sum(1).clamp(1e-7, 1.0 - 1e-7)
        d = (torch.log(qt / (1.0 - qt)) - torch.log(q15 / (1.0 - q15))).clamp(-clip, clip)
        return d[:, None]
    if mode == 'presence_sign':
        nc = M.N_CHOICES[query_var]
        fp = M.BAND_LAYOUT[query_var]['first_positive']
        q15_0 = p15[:, 0].clamp_min(1e-7)
        q15_l = p15[:, 1:fp].sum(1).clamp_min(1e-7)
        q15_g = p15[:, fp:nc].sum(1).clamp_min(1e-7)
        qt_0 = pt[:, 0].clamp_min(1e-7)
        qt_l = pt[:, 1:fp].sum(1).clamp_min(1e-7)
        qt_g = pt[:, fp:nc].sum(1).clamp_min(1e-7)
        dl = (torch.log(qt_l / qt_0) - torch.log(q15_l / q15_0)).clamp(-clip, clip)
        dg = (torch.log(qt_g / qt_0) - torch.log(q15_g / q15_0)).clamp(-clip, clip)
        return torch.stack([dl, dg], dim=1)
    raise ValueError(f'unknown shift mode {mode}')


def apply_shift_to_probs(probs, sel, tvar, t_mode, alpha_eff, delta):
    """Apply combined shift vector `delta` [n_sel, D] scaled by `alpha_eff` to `probs[sel]` in place."""
    if t_mode == 'adult_cats':
        na = common.ADULT_RANGES
        pa = probs[sel, :na].double()
        tot_a = pa.sum(1, keepdim=True)
        new_a = torch.softmax(pa.clamp_min(1e-30).log() + alpha_eff * delta, dim=1) * tot_a
        probs[sel, :na] = new_a.to(probs.dtype)
    elif t_mode == 'cats':
        nc = M.N_CHOICES[tvar]
        pa = probs[sel, :nc].double()
        new_a = torch.softmax(pa.clamp_min(1e-30).log() + alpha_eff * delta, dim=1)
        probs[sel, :nc] = new_a.to(probs.dtype)
    elif t_mode == 'presence_pos':
        nc = M.N_CHOICES[tvar]
        d = delta[:, 0]
        p0 = probs[sel, 0].double()
        p1 = probs[sel, 1:nc].double().sum(1)
        fac = torch.exp(alpha_eff * d)
        p1_new = (p1 * fac) / (p0 + p1 * fac).clamp_min(1e-30)
        p0_new = (1.0 - p1_new).clamp_min(0.0)
        sc = torch.where(p1 > 1e-30, p1_new / p1.clamp_min(1e-30), torch.zeros_like(p1))
        probs[sel, 0] = p0_new.to(probs.dtype)
        probs[sel, 1:nc] = (probs[sel, 1:nc].double() * sc[:, None]).to(probs.dtype)
    elif t_mode == 'presence_sign':
        nc = M.N_CHOICES[tvar]
        fp = M.BAND_LAYOUT[tvar]['first_positive']
        fl = torch.exp(alpha_eff * delta[:, 0])
        fg = torch.exp(alpha_eff * delta[:, 1])
        p0 = probs[sel, 0].double()
        pl = probs[sel, 1:fp].double().sum(1)
        pg = probs[sel, fp:nc].double().sum(1)
        Z = (p0 + pl * fl + pg * fg).clamp_min(1e-30)
        probs[sel, 0] = (p0 / Z).to(probs.dtype)
        probs[sel, 1:fp] = (probs[sel, 1:fp].double() * (fl / Z)[:, None]).to(probs.dtype)
        probs[sel, fp:nc] = (probs[sel, fp:nc].double() * (fg / Z)[:, None]).to(probs.dtype)
    else:
        raise ValueError(f'unknown shift mode {t_mode}')
    nc_v = M.N_CHOICES[tvar]
    probs[sel, :nc_v] = probs[sel, :nc_v] / probs[sel, :nc_v].sum(1, keepdim=True).clamp_min(1e-30)


@torch.no_grad()
def build_plan(models, target_year, cfg, out_dir, eval_ctx=None):
    """Score all configured candidates on the already-loaded networks, write shift_weights.csv, and return the active
    shift plan dict `{slot_idx: (target_var, target_mode, alpha_eff, [(survey, query_var, qmode, mix, blend_share)])}`,
    or None when disabled, in PUF_YEAR, or in real_puf mode."""
    if not cfg or not cfg.get('enabled', False):
        return None
    if int(target_year) == int(common.PUF_YEAR) or common.REAL_PUF:
        return None
    if len(models) < 2:
        common.say('survey_shift: needs at least 2 pooled models for seed reliability (ICC); skipping')
        return None

    t0 = time.time()
    icc_floor = float(cfg['icc_floor'])
    clip = float(cfg['clip'])
    gap_scale = float(cfg['gap_scale'])
    n_ref = int(cfg['ref_records'])
    ref_seed = int(cfg['ref_seed'])
    candidates = cfg['candidates']

    avail = available_survey_years()
    _validate_candidates(candidates, avail)

    device = next(models[0]['network'].parameters()).device
    ref_vals, pop_w = sample_ref_puf(n_ref, ref_seed)
    ref_vals = ref_vals.to(device)
    N = len(ref_vals)
    sel_all = torch.arange(N, device=device)

    rows = []
    ctx = eval_ctx(device) if eval_ctx is not None else torch.no_grad()
    with ctx:
        for c in candidates:
            tvar, src, qvar, mode, cap = c['target'], c['survey'], c['query'], c['mode'], float(c['cap'])
            mix, gap = year_mix_and_gap(avail[src], int(target_year))
            prox = math.exp(-gap / gap_scale)

            # Representative leak-free conditioning context matching generation order.
            filled = torch.zeros((N, len(P)), dtype=torch.bool, device=device)
            if tvar in ('age_range', 'married', 'n_dep'):
                pass
            elif tvar in ('n_dep_ctc', 'n_dep_eitc'):
                for u in ('married', 'n_dep', 'age_range'):
                    if src in M.PRESENT_ON[u]:
                        filled[:, IDX[u]] = True
            else:
                hset = hide_set_for(qvar)
                for u in P:
                    if 'puf' in M.PRESENT_ON[u] and src in M.PRESENT_ON[u] and u not in hset:
                        filled[:, IDX[u]] = True

            d_seeds = []
            for m in models:
                p15, pt = query_survey_probs(m['network'], ref_vals, filled, sel_all, src, qvar, mix)
                d_seeds.append(compute_shift_vec(p15, pt, qvar, mode, clip=clip).cpu().numpy())
            D = np.stack(d_seeds, axis=0)  # [M, N, K]
            m_n = D.shape[0]
            d_bar = D.mean(axis=0)
            s_tot = float(np.sum(pop_w * np.sum(d_bar ** 2, axis=1)))
            v_ind = float(np.sum(pop_w * np.sum(np.sum((D - d_bar[None]) ** 2, axis=0) / (m_n - 1), axis=1)))
            v_seed = v_ind / m_n
            denom = s_tot + (m_n - 1) * v_seed
            icc = max(0.0, (s_tot - v_seed) / denom) if denom > 1e-12 else 0.0
            rms_shift = math.sqrt(s_tot / D.shape[2])
            rel = icc if icc >= icc_floor else 0.0
            alpha = cap * rel * prox
            rows.append({
                'year': int(target_year), 'target_var': tvar, 'survey': src, 'query_var': qvar,
                'mode': mode, 'cap': cap,
                'survey_mix': ';'.join(f'{y}:{w:.3f}' for y, w in mix),
                'mix_obj': mix,
                'gap': round(gap, 3), 'proximity': round(prox, 4),
                'rms_shift': round(rms_shift, 4), 'icc': round(icc, 4),
                'reliability': round(rel, 4), 'alpha': round(alpha, 4),
                'alpha_raw': alpha,
            })

    by_tvar = {}
    for r in rows:
        if r['alpha_raw'] > 0:
            by_tvar.setdefault(r['target_var'], []).append(r)

    for r in rows:
        grp = by_tvar.get(r['target_var'], [])
        if r['alpha_raw'] > 0 and grp:
            a_eff = max(x['alpha_raw'] for x in grp)
            a_sum = sum(x['alpha_raw'] for x in grp)
            r['alpha_eff'] = round(a_eff, 4)
            r['blend_share'] = round(r['alpha_raw'] / a_sum, 4)
        else:
            r['alpha_eff'] = 0.0
            r['blend_share'] = 0.0

    slots_plan = {}
    for tvar, grp in by_tvar.items():
        a_eff = max(x['alpha_raw'] for x in grp)
        a_sum = sum(x['alpha_raw'] for x in grp)
        t_mode = grp[0]['mode']
        if tvar in M.AMOUNTS and M.BAND_LAYOUT[tvar]['first_positive'] > 1:
            t_mode = 'presence_sign'
        sources = tuple((x['survey'], x['query_var'], x['mode'], tuple(x['mix_obj']), x['alpha_raw'] / a_sum)
                        for x in grp)
        slots_plan[IDX[tvar]] = (tvar, t_mode, a_eff, sources)

    df = pd.DataFrame([{k: v for k, v in r.items() if k not in ('mix_obj', 'alpha_raw')} for r in rows])
    os.makedirs(out_dir, exist_ok=True)
    df.to_csv(os.path.join(out_dir, 'shift_weights.csv'), index=False)
    common.say(f'survey_shift: scored {len(rows)} candidates in {time.time() - t0:.1f}s '
               f'({len(slots_plan)} active target variables):')
    active_df = df[df['alpha'] > 0][['target_var', 'survey', 'query_var', 'cap', 'gap', 'icc',
                                     'alpha', 'alpha_eff', 'blend_share']]
    common.say(active_df.to_string(index=False) if len(active_df) else '  (no active shifts)')
    return {'clip': clip, 'slots': slots_plan} if slots_plan else None


@torch.no_grad()
def apply_puf_shifts(model, values, filled, slot, probs, shift_plan):
    """Apply active survey shifts to `probs` on adult filer rows whose current `slot` is in `shift_plan`."""
    slots_plan = shift_plan['slots']
    clip = shift_plan['clip']
    j_age = IDX['age_range']
    is_dep = filled[:, j_age] & (values[:, NC + j_age] >= common.ADULT_RANGES)
    out = None
    for tj, (tvar, t_mode, alpha_eff, sources) in slots_plan.items():
        mask = (slot == tj)
        if t_mode != 'adult_cats':
            mask = mask & ~is_dep
        if not bool(mask.any()):
            continue
        sel = torch.nonzero(mask, as_tuple=True)[0]
        combined = None
        for src, qvar, qmode, mix, b_sh in sources:
            p15, pt = query_survey_probs(model, values, filled, sel, src, qvar, mix)
            d = compute_shift_vec(p15, pt, qvar, qmode, clip=clip)
            if t_mode == 'presence_sign' and qmode == 'presence_pos':
                d = d.expand(-1, 2)
            combined = b_sh * d if combined is None else (combined + b_sh * d)
        if out is None:
            out = probs.clone()
        apply_shift_to_probs(out, sel, tvar, t_mode, alpha_eff, combined)
    return probs if out is None else out
