"""The network, and how a record is coded for it.

A record is a row of "slots", one per variable. The first two slots, the source (PUF, SCF, CEX, CPS or SIPP) and the
year, are always shown. The other slots are the predicted slots, in the fixed order PREDICTED. An amount is stored as
a band: band 0 is exactly zero, then come the negative bands, then the positive ones. Every other slot is a category.
A slot that a source never has is absent (stored as -1): the network never sees it and is never asked to predict it.
The network is a transformer, a kind of neural network in which each slot's value is read in the light of every other
shown slot. For each hidden slot it gives a probability for each possible value. Training hides a random subset of
each record's slots and scores the predictions of the hidden ones. FEATURES.md, "2. Pretraining", describes the network.
"""
import math

import numpy as np
import pandas as pd
import pyarrow.parquet as pq
import torch
import torch.nn as nn

from shared import common
from pretrain import qgroups

# ---- The slots ----

SOURCES = ['puf', 'scf', 'cex', 'cps', 'sipp']   # this order sets each source's seed in held_back
CONTEXT = ['source', 'year']
YEARS = sorted({int(y) for y in pq.read_table(common.TABLE, columns=['year']).column('year').to_pylist()})
_EDGES = common.edges()
META = common.meta()
FILER = ['filer']
# Full filing status (1 single, 2 joint, 3 separate, 4 head of household; the value 0 is never used), and the number
# of children for the child credit and for the EITC (0 to 3, where 3 means 3 or more). On the PUF and the CPS; absent
# on the SCF and the CEX.
TAX_STATUS = dict(META['tax_categories'])
AGE_RANGES = common.N_RANGES                       # six adult age ranges and three for dependent filers (ages.py)
AGE_PROBS = [f'age_p{k}' for k in range(AGE_RANGES)]   # the chance of each age range, on PUF rows with no range
KG_PIECES = META['kg_pieces']
# The table's other items, in table order: PUF-only items and items shared with the surveys.
ITEMS = META['items']
CATEGORIES = META['categories']                    # yes/no items: k1_owner (shared) and owns_business (SCF)
CPS_CATEGORIES = META['cps_categories']            # CPS-only categories (dependents' ages, sex): {slot: number of values}
# The exact ages of the primary filer and the spouse, on the SCF, the CEX and the CPS. PERSON_CATEGORIES holds these
# and the CPS-only categories.
EXACT_AGES = list(META['exact_ages'])
PERSON_CATEGORIES = META['person_categories']
# The AGI group label: on PUF rows, the record's band-AGI group, one of 12 (qgroups.py); absent on the surveys.
# {label: number of values}
LABELS = {v: int(d['values']) for v, d in META['labels'].items()}
PUF_LABELS = [v for v in LABELS if META['labels'][v]['source'] == 'puf']   # agi_group
assert PUF_LABELS == list(LABELS), 'labels on the PUF only'
# The SIPP-only categories: whether each adult's tips come mostly from leisure and hospitality. {slot: values}
SIPP_CATEGORIES = META['sipp_categories']
# The SCF-only categories: the industry group of the household's largest business of each kind (Schedule C,
# partnership, S corporation). 0 is none, 1 to 7 are the SCF's public industry groups, 8 is no industry code.
# {slot: values}
SCF_CATEGORIES = META['scf_categories']
# Categories the PUF and the CPS share beyond the type: the earnings split code. 0 is none; 1 to 3 give the range of
# the primary filer's share of the couple's earnings (EARNSPLIT's ranges). PUF_SHARES are the shared slots that are
# shares: the spouse's share of the couple's self-employment income.
SHARED_CATEGORIES = META['shared_categories']
PUF_SHARES = list(META['puf_shares'])
ES_PROBS = [f'es_p{k}' for k in range(SHARED_CATEGORIES['earn_split'])]   # the chance of each code, on PUF rows with none
CATEGORICAL = ['married', 'n_dep', 'age_range'] + FILER + list(TAX_STATUS) + list(CATEGORIES) + list(PERSON_CATEGORIES) \
    + list(LABELS) + list(SIPP_CATEGORIES) + list(SCF_CATEGORIES) + list(SHARED_CATEGORIES)
# The SCF-only slots: the balance sheet (with the home mortgage as a share of the home's value), the unrealized
# gains, and owns_business. Net worth is not a slot; it is computed from the balance sheet in dollars.
SCF_SLOTS = list(META['scf_amounts']) + [c for c, o in CATEGORIES.items() if o == 'scf'] + list(SCF_CATEGORIES)
NET_WORTH_PARTS = dict(META['net_worth_parts'])
RATIOS = {k: tuple(v) for k, v in META['ratios'].items()}   # slot: (the dollar item it makes, the item's base)
# The survey items with a reporting form (fillin.py) have one slot, the amount on the tax data's definition, drawn
# during training. What the survey reported is not a slot: it enters only through the reporting form.
CEX_SLOTS = list(META['cex_amounts'])     # the consumption categories, on the CEX only
# The CPS's person items and childcare. The spouse's share of wages is on the SIPP too.
CPS_SLOTS = list(META['cps_amounts']) + list(CPS_CATEGORIES)
SIPP_SLOTS = list(META['sipp_amounts']) + list(SIPP_CATEGORIES)   # each adult's tips and leisure flag, on the SIPP only
# The order of the predicted slots: the type (married, dependents, age range), the filing flag, full filing status and
# the credit children, then the amounts. Generation draws a batch's own items in this order.
TYPE_SLOTS = ['married', 'n_dep', 'age_range']
PREDICTED = (TYPE_SLOTS + FILER + list(TAX_STATUS) + PUF_LABELS + ['wages', 'txbl_int', 'dividends', 'capital_gains'] + KG_PIECES
             + list(ITEMS) + ['other_agi'] + [c for c, o in CATEGORIES.items() if o == 'shared']
             + PUF_SHARES + list(SHARED_CATEGORIES) + SCF_SLOTS + CEX_SLOTS + EXACT_AGES + CPS_SLOTS + SIPP_SLOTS)
AMOUNTS = [v for v in PREDICTED if v not in CATEGORICAL]
SLOTS = CONTEXT + PREDICTED
# The sources that have each slot. A slot that only one source has is "owned" by that source.
PRESENT_ON = {v: set(s) for v, s in META['present_on'].items()}
assert set(PREDICTED) <= set(PRESENT_ON), set(PREDICTED) - set(PRESENT_ON)
OWNED_BY = {v: next(iter(PRESENT_ON[v])) for v in PREDICTED if len(PRESENT_ON[v]) == 1}
# Totals and flags that are computed from their parts and never drawn. k1_owner is 1 when any of its parts is
# nonzero. kg_st and kg_lt are computed too, each from this year's net less its carryover (option (d)), so capital gains
# is the sum of the drawn parts: this year's two nets less the two carryovers, plus the distributions.
_CG_PARTS = {}
for _p in KG_PIECES:
    for _q, _s in META['computed_totals'].get(_p, {_p: 1}).items():
        _CG_PARTS[_q] = _CG_PARTS.get(_q, 0) + _s
COMPUTED = {'capital_gains': _CG_PARTS, **META['computed_totals']}
COMPUTED_FLAGS = META['computed_flags']


def column(v):
    """The training table's column for a predicted slot. For an amount this is the band column, <item>_band."""
    return v if v in CATEGORICAL else v + '_band'


# ---- The bands of each amount ----

def band_layout():
    """For each amount: the number of bands, the first positive band, and, for each positive band, the share of the
    owning source's positive weight at or below the band's top."""
    layout = {}
    for a in AMOUNTS:
        recs = [_EDGES[f'{s}/{y}/{a}'] for s in SOURCES for y in YEARS if 'positive' in _EDGES.get(f'{s}/{y}/{a}', {})]
        n = {r['n_bands'] for r in recs}
        assert len(n) == 1, f'{a}: band counts differ by source'
        n = n.pop()
        # The owning source is the one source that has the amount, or the PUF if it has it, or else the first of the
        # surveys that have it, in the order of SOURCES.
        owner = OWNED_BY.get(a, 'puf' if 'puf' in PRESENT_ON[a] else next(s for s in SOURCES if s in PRESENT_ON[a]))
        # The owner's latest year that has the amount (for net worth, the last SCF wave).
        top = list(next(_EDGES[f'{owner}/{y}/{a}'] for y in reversed(YEARS)
                        if 'positive' in _EDGES.get(f'{owner}/{y}/{a}', {}))['positive']['probs']) + [1.0]
        layout[a] = {'n_bands': n, 'first_positive': n - len(top), 'positive_top': top}
    return layout


BAND_LAYOUT = band_layout()
N_CHOICES = {'married': 2, 'n_dep': 4, 'age_range': AGE_RANGES, 'filer': 2, **TAX_STATUS, **{c: 2 for c in CATEGORIES},
             **PERSON_CATEGORIES, **LABELS, **SIPP_CATEGORIES, **SCF_CATEGORIES, **SHARED_CATEGORIES,
             **{a: BAND_LAYOUT[a]['n_bands'] for a in AMOUNTS}}
MAX_CHOICES = max(N_CHOICES.values())


# ---- The token table ----
# The network reads each slot's value as a "token", an index into one table of learned vectors. Token 0 is the mask
# token, which stands for a hidden or absent value. All amounts share one block of band tokens, lined up by meaning:
# zero has one token for every amount, the k-th most negative band shares a token across amounts, and so does the
# k-th positive band.
MASK = 0
MAX_NEGATIVE = max(BAND_LAYOUT[a]['first_positive'] - 1 for a in AMOUNTS)
MAX_POSITIVE = max(BAND_LAYOUT[a]['n_bands'] - BAND_LAYOUT[a]['first_positive'] for a in AMOUNTS)
BLOCK_SIZES = {'source': len(SOURCES), 'year': len(YEARS), 'married': 2, 'n_dep': 4, 'age_range': AGE_RANGES,
               'band': 1 + MAX_NEGATIVE + MAX_POSITIVE, 'filer': 2, **TAX_STATUS, **{c: 2 for c in CATEGORIES},
               **PERSON_CATEGORIES, **LABELS, **SIPP_CATEGORIES, **SCF_CATEGORIES, **SHARED_CATEGORIES}
BLOCK_START, _next = {}, 1
for _name, _size in BLOCK_SIZES.items():
    BLOCK_START[_name] = _next
    _next += _size
VOCAB = _next


def _token_table():
    """The token of each value of each slot: [slots, MAX_CHOICES]."""
    table = torch.zeros(len(SLOTS), MAX_CHOICES, dtype=torch.long)
    for j, slot in enumerate(SLOTS):
        if slot not in AMOUNTS:
            table[j, :BLOCK_SIZES[slot]] = BLOCK_START[slot] + torch.arange(BLOCK_SIZES[slot])
            continue
        first_pos, n = BAND_LAYOUT[slot]['first_positive'], BAND_LAYOUT[slot]['n_bands']
        bands = torch.arange(n)
        shared = torch.where(bands < first_pos, bands, 1 + MAX_NEGATIVE + bands - first_pos)
        table[j, :n] = BLOCK_START['band'] + shared
    return table


TOKEN_OF = _token_table()


# ---- Reading the training table ----

def read_table():
    """Reads the training table and checks it. The split column is set to 'test' for the 2% test set (held_back)
    and 'train' for the rest, and q (the grouped weighting, qgroups.py) is added."""
    # 1. Read the table.
    table = pd.read_parquet(common.TABLE)
    # 2. Check the values.
    used = ['source', 'year', 'weight', 'married', 'n_dep', 'household_id', 'filer_p'] + [column(v) for v in PREDICTED] \
        + AGE_PROBS + ES_PROBS
    n_missing = table[used].isna().sum()
    if n_missing.any():
        raise ValueError(f'missing values in the training table:\n{n_missing[n_missing > 0]}')
    assert table['source'].isin(SOURCES).all() and (table['weight'] > 0).all()
    assert table['married'].isin([0, 1]).all() and table['n_dep'].isin(range(4)).all()
    # The age range is -1 only on PUF records with no range, which carry the chance of each range instead.
    no_range = table['age_range'] == -1
    assert table['age_range'].between(-1, AGE_RANGES - 1).all() and (table.loc[no_range, 'source'] == 'puf').all()
    assert np.allclose(table.loc[no_range, AGE_PROBS].sum(1), 1) and (table.loc[~no_range, AGE_PROBS] == 0).all().all()
    everywhere = lambda v: PRESENT_ON[v] == set(SOURCES)
    for a in AMOUNTS:
        assert table[a + '_band'].between(0 if everywhere(a) else -1, N_CHOICES[a] - 1).all(), a
    # The filing flag is 1 on every PUF row. On CPS rows it is drawn from filer_p in each pass (train.py).
    puf, cps = table.source == 'puf', table.source == 'cps'
    assert (table.loc[puf, 'filer'] == 1).all() and (table.loc[puf, 'filer_p'] == 1).all()
    assert table.loc[cps, 'filer_p'].between(0, 1).all()
    for c, n in TAX_STATUS.items():
        assert table[c].between(-1, n - 1).all(), c
    assert table.loc[table.filing_status >= 0, 'filing_status'].isin([1, 2, 3, 4]).all()
    have = table.filing_status >= 0
    assert ((table.loc[have, 'filing_status'] == 2) == (table.loc[have, 'married'] == 1)).all(), \
        'mars 2 (joint) exactly when married; separate returns are not married'
    for c in CATEGORIES:
        assert table[c].between(0 if everywhere(c) else -1, 1).all(), c
    for c, n in {**PERSON_CATEGORIES, **LABELS, **SIPP_CATEGORIES, **SCF_CATEGORIES, **SHARED_CATEGORIES}.items():
        assert table[c].between(-1, n - 1).all(), c
    # The earnings split code is -1 on surveys without it, and on PUF records with no code, which carry the chance of
    # each code instead.
    none = (table['earn_split'] == -1) & (table['source'] == 'puf')
    assert table.loc[table.source == 'cps', 'earn_split'].ge(0).all()
    assert np.allclose(table.loc[none, ES_PROBS].sum(1), 1) and (table.loc[~none, ES_PROBS] == 0).all().all()
    for a in PREDICTED:
        assert (table.loc[~table.source.isin(PRESENT_ON[a]), column(a)] == -1).all(), a
    # 3. Mark the test set and add q.
    table['split'] = np.where(held_back(table), 'test', 'train')
    table['q'] = qgroups.q_of(table)
    assert (table['q'] > 0).all() and np.isfinite(table['q']).all()
    return table


def filer_draws(table, device):
    """The CPS rows and their chances of filing, from which train.py draws the filing flag."""
    rows = np.flatnonzero((table['source'] == 'cps').to_numpy())
    return (torch.tensor(rows, device=device),
            torch.tensor(table['filer_p'].to_numpy(float)[rows], dtype=torch.float32, device=device))


def age_draws(table, device):
    """The rows with no age range and their chances of each range, from which train.py draws a range."""
    rows = np.flatnonzero(table['age_range'].to_numpy() == -1)
    return (torch.tensor(rows, device=device),
            torch.tensor(table[AGE_PROBS].to_numpy()[rows], dtype=torch.float32, device=device))


def earn_draws(table, device):
    """The PUF rows with no earnings split code and their chances of each code, from which train.py draws a code."""
    rows = np.flatnonzero((table['earn_split'].to_numpy() == -1) & (table['source'] == 'puf').to_numpy())
    return (torch.tensor(rows, device=device),
            torch.tensor(table[ES_PROBS].to_numpy()[rows], dtype=torch.float32, device=device))


def held_back(table):
    """Whether each row is in the 2% test set. One uniform number is drawn for each household within each source,
    and all the tax units and implicates of an SCF household share it."""
    s = common.SETTINGS['training']
    out = np.zeros(len(table), dtype=bool)
    for k, src in enumerate(SOURCES):
        sel = (table['source'] == src).to_numpy()
        hh = table.loc[sel, 'household_id']
        ids = np.sort(hh.unique())
        u = pd.Series(np.random.default_rng(s['holdback_seed'] + k).random(len(ids)), index=ids)
        out[sel] = hh.map(u).to_numpy() < s['holdback_share']
    return out


def training_weights(table, use_q=True):
    """Each row's survey weight times q, rescaled to sum to the number of records within each source and split.
    Without q these are the population weights."""
    w = table['weight'].astype(float)
    if use_q:
        w = w * table['q'].astype(float)
    total = w.groupby([table['source'], table['split']]).transform('sum')
    count = w.groupby([table['source'], table['split']]).transform('size')
    return (w * count / total).to_numpy()


def encode(table, device='cpu'):
    """The rows as tensors (arrays on the device). values[:, j] is the index of slot j's value within its variable
    (-1 where absent). Also the training weights (with q), and the population weights (without q), which are used for
    averages that describe the population."""
    cols = [table['source'].map(SOURCES.index), table['year'].map(YEARS.index)] + \
           [table[column(v)] for v in PREDICTED]
    values = np.column_stack([np.asarray(c, dtype=np.int64) for c in cols])
    return {'values': torch.tensor(values, device=device),
            'weight': torch.tensor(training_weights(table), dtype=torch.float32, device=device),
            'pop_weight': torch.tensor(training_weights(table, use_q=False), dtype=torch.float32, device=device)}


# ---- Packing: a batch of one source carries only that source's slots ----
# SOURCE_SLOTS[src] lists the positions in SLOTS that a record of src carries: the two context slots, then its
# predicted slots in the order of PREDICTED. A packed record is values[:, SOURCE_SLOTS[src]].
SOURCE_SLOTS = {src: tuple([0, 1] + [len(CONTEXT) + j for j, v in enumerate(PREDICTED) if src in PRESENT_ON[v]])
                for src in SOURCES}
_SLOT_TENSORS = {}
_TOKEN_OF = {}
_SHARE_GATE_META = {}


def slot_tensor(slots, device):
    """The slot positions as a tensor on the device, made once and kept."""
    key = (slots, str(device))
    if key not in _SLOT_TENSORS:
        _SLOT_TENSORS[key] = torch.tensor(slots, dtype=torch.long, device=device)
    return _SLOT_TENSORS[key]


def token_table(device):
    """TOKEN_OF cached on device so forward passes never copy it from CPU."""
    key = str(device)
    if key not in _TOKEN_OF:
        _TOKEN_OF[key] = TOKEN_OF.to(device)
    return _TOKEN_OF[key]


def predicted_of(slots):
    """The PREDICTED indices of a list of slot positions (the positions after the two context slots)."""
    return [s - len(CONTEXT) for s in slots[len(CONTEXT):]]


def pack(values, hidden, slots):
    """Full-width values [records, SLOTS] and hidden [records, PREDICTED], cut down to the given slots."""
    st = slot_tensor(slots, values.device)
    return values[:, st], hidden[:, st[len(CONTEXT):] - len(CONTEXT)]


def token_ids(values, hidden, slots):
    """The token of each slot. Hidden and absent slots get the mask token; absent slots are also left out of
    attention, the step in which each slot reads the others. slots gives the SLOTS position of each column of
    values."""
    slot = slot_tensor(slots, values.device)
    ids = token_table(values.device)[slot, values.clamp(min=0)]
    full_hidden = torch.cat([torch.zeros_like(hidden[:, :len(CONTEXT)]), hidden], 1)
    return torch.where(full_hidden | (values < 0), MASK, ids)


# ---- Shares, shown only after married and their bases ----
# The spouse's share of the couple's wages (and of its self-employment income) exists only for a married unit that has
# some of the item. If it were shown, its presence alone would tell the network that the unit is married and has the
# item, but generation draws married and the amounts before the share. In training, and in every use of the network,
# a share is therefore absent while married or any of its bases (meta "share_gates") is hidden. A base the source
# lacks counts as zero.
# SHARE_GATES: {the share's PREDICTED index: (married's index, [its bases' indices])}
SHARE_GATES = {PREDICTED.index(s): (PREDICTED.index('married'), [PREDICTED.index(b) for b in bases])
               for s, bases in META['share_gates'].items()}


def gate_shares(values, hidden, slots):
    """Packed values and hidden, with each share made absent where married, or any of its bases that the source has,
    is hidden. Returns new tensors."""
    gated = _SHARE_GATE_META.get(slots)
    if gated is None:
        at = {j: k for k, j in enumerate(predicted_of(slots))}
        gated = tuple((at[s], at[m], tuple(at[b] for b in bases if b in at))
                      for s, (m, bases) in SHARE_GATES.items() if s in at)
        _SHARE_GATE_META[slots] = gated
    if not gated:
        return values, hidden
    values, hidden = values.clone(), hidden.clone()
    nc = len(CONTEXT)
    for ks, km, kbs in gated:
        off = hidden[:, km] | (values[:, nc + km] < 0)
        for kb in kbs:
            off = off | hidden[:, kb] | (values[:, nc + kb] < 0)
        values[:, nc + ks] = torch.where(off, -1, values[:, nc + ks])
        hidden[:, ks] = hidden[:, ks] & ~off
    return values, hidden


def share_presence(values, hidden):
    """Full-width values and hidden in one source's view, with each share present and hidden exactly when married and
    the view's bases are shown, married is 1, and some base is above zero. Otherwise the share is absent."""
    values, hidden = values.clone(), hidden.clone()
    for s, (m, bases) in SHARE_GATES.items():
        vm = values[:, len(CONTEXT) + m]
        asked = ~hidden[:, m] & (vm == 1)
        some = torch.zeros_like(asked)
        for b in bases:
            vb = values[:, len(CONTEXT) + b]
            asked = asked & (~hidden[:, b] | (vb < 0))
            some = some | (vb > 0)
        asked = asked & some
        values[:, len(CONTEXT) + s] = torch.where(asked, 0, -1)
        hidden[:, s] = asked
    return values, hidden


# ---- Output heads grouped by source presence ----
# Heads present on the exact same set of sources share one padded parameter tensor [n_group_heads, MAX_CHOICES, width]
# (and bias [n_group_heads, MAX_CHOICES]). Unused groups receive grad=None and zero AdamW weight decay on batches from
# other sources, preserving exact per-head optimizer dynamics while cutting stacked_heads kernel launches and AdamW
# parameter count dramatically.
_HEAD_GROUPS = []
_HEAD_LOC = [None] * len(PREDICTED)
_grp_by_key = {}
for _j, _v in enumerate(PREDICTED):
    _key = frozenset(PRESENT_ON[_v])
    if _key not in _grp_by_key:
        _grp_by_key[_key] = len(_HEAD_GROUPS)
        _HEAD_GROUPS.append((_key, []))
    _g = _grp_by_key[_key]
    _HEAD_LOC[_j] = (_g, len(_HEAD_GROUPS[_g][1]), N_CHOICES[_v])
    _HEAD_GROUPS[_g][1].append(_j)
_HEAD_GROUPS = tuple((k, tuple(js)) for k, js in _HEAD_GROUPS)
_HEAD_LOC = tuple(_HEAD_LOC)
_STACK_META = {}


def _stack_meta(pred_js, device):
    """Cached (group_ids, permutation, pad_mask, full_groups) to assemble stacked head weights/biases for pred_js."""
    key = (pred_js, str(device))
    meta = _STACK_META.get(key)
    if meta is None:
        grp_ids = tuple(dict.fromkeys(_HEAD_LOC[j][0] for j in pred_js))
        offset, off = {}, 0
        for g in grp_ids:
            offset[g] = off
            off += len(_HEAD_GROUPS[g][1])
        perm = torch.tensor([offset[_HEAD_LOC[j][0]] + _HEAD_LOC[j][1] for j in pred_js],
                            dtype=torch.long, device=device)
        ncs = torch.tensor([_HEAD_LOC[j][2] for j in pred_js], dtype=torch.long, device=device)
        pad_mask = torch.arange(MAX_CHOICES, device=device)[None, :] >= ncs[:, None]
        full_groups = (len(pred_js) == off) and (len(set(pred_js)) == off)
        meta = (grp_ids, perm, pad_mask, full_groups)
        _STACK_META[key] = meta
    return meta


# ---- The network ----

def safe_chunk(n_slots, limit=20_000):
    """The number of records to run through the network at once when no training is done. One chunk's attention
    scores (records x heads x slots x slots) stay under 1 billion entries, half the size at which PyTorch's masked
    attention fails."""
    heads = common.SETTINGS['network']['heads']
    return max(1, min(limit, int(1e9 // (heads * n_slots * n_slots))))


class SlotTransformer(nn.Module):
    """The network. Each slot's input is the vector of its token plus a vector for the slot itself. The encoder
    layers let each slot read the others, and one output layer per predicted variable turns the last layer into
    probabilities. Each call runs on one source's slots: values has one column per position in slots (the context
    first) and hidden one per predicted position."""

    def __init__(self, width, layers, heads, ffn, dropout):
        super().__init__()
        self.settings = dict(width=width, layers=layers, heads=heads, ffn=ffn, dropout=dropout)
        self.token_embedding = nn.Embedding(VOCAB, width)
        self.slot_embedding = nn.Parameter(torch.randn(len(SLOTS), width) * 0.02)
        layer = nn.TransformerEncoderLayer(width, heads, ffn, dropout, batch_first=True, norm_first=True)
        self.encoder = nn.TransformerEncoder(layer, layers, enable_nested_tensor=False)
        self.final_norm = nn.LayerNorm(width)
        self.head_w = nn.ParameterList(
            nn.Parameter(torch.zeros(len(js), MAX_CHOICES, width)) for _, js in _HEAD_GROUPS)
        self.head_b = nn.ParameterList(
            nn.Parameter(torch.zeros(len(js), MAX_CHOICES)) for _, js in _HEAD_GROUPS)
        # Initialize each head j in PREDICTED order identically to nn.Linear(width, N_CHOICES[v]) so padded entries
        # stay 0 and initial weights / RNG progression match the per-head nn.ModuleList layout bit-for-bit.
        bound = 1.0 / math.sqrt(width)
        with torch.no_grad():
            for j in range(len(PREDICTED)):
                g, loc, nc = _HEAD_LOC[j]
                self.head_w[g][loc, :nc].uniform_(-bound, bound)
                self.head_b[g][loc, :nc].uniform_(-bound, bound)

    def head_logits(self, h, j):
        """Unnormalized logits for predicted slot j from last-layer vectors h [..., width]."""
        g, loc, nc = _HEAD_LOC[j]
        return nn.functional.linear(h, self.head_w[g][loc, :nc], self.head_b[g][loc, :nc])

    def _eval_encoder(self, x, mask, read=None):
        """Evaluation-mode forward through self.encoder for bfloat16 inputs, using scaled dot-product attention
        directly so both masked and unmasked bfloat16 calls stay fast. read, if given, is a tensor of positions. In the
        last layer every position still takes part in attention, but the steps after it (the output projection, the
        residual and the feed-forward block) work on those positions alone, and only they are returned."""
        B, L, D = x.shape
        H = self.settings['heads']
        dh = D // H
        attn_m = None if mask is None else (~mask)[:, None, None, :]
        for ly in self.encoder.layers:
            h = ly.norm1(x)
            qkv = nn.functional.linear(h, ly.self_attn.in_proj_weight, ly.self_attn.in_proj_bias)
            q, k, v = qkv.chunk(3, dim=-1)
            q = q.view(B, L, H, dh).transpose(1, 2)
            k = k.view(B, L, H, dh).transpose(1, 2)
            v = v.view(B, L, H, dh).transpose(1, 2)
            a = nn.functional.scaled_dot_product_attention(q, k, v, attn_mask=attn_m).transpose(1, 2)
            if read is not None and ly is self.encoder.layers[-1]:
                a, x = a[:, read], x[:, read]
            x = x + ly.self_attn.out_proj(a.contiguous().view(x.shape))
            del h, qkv, q, k, v, a
            x = x + ly.linear2(nn.functional.relu(ly.linear1(ly.norm2(x))))
        return x

    def last_layer(self, values, hidden, slots, no_pad=False, read=None):
        """The network's last layer at each position: [records, len(slots), width]. When no_pad is True, the caller
        guarantees no slot in values is absent (< 0), so no attention mask is built. read, if given, is a tuple of
        positions in slots, and only those positions are returned [records, len(read), width]. In bfloat16 evaluation
        the last layer's steps after attention then run on those positions alone."""
        x = self.token_embedding(token_ids(values, hidden, slots)) + self.slot_embedding[slot_tensor(slots, values.device)]
        read = None if read is None else slot_tensor(read, values.device)
        mask = None if no_pad else values < 0
        if not self.training and x.dtype == torch.bfloat16:
            return self.final_norm(self._eval_encoder(x, mask, read))
        h = self.final_norm(self.encoder(x, src_key_padding_mask=mask))
        return h if read is None else h[:, read]

    def head_log_probs(self, h, slots, target_js):
        """Log-probabilities for only the requested predicted slots target_js, running only those output layers in
        32-bit arithmetic."""
        pos = {j: len(CONTEXT) + k for k, j in enumerate(predicted_of(slots))}
        hf = h.float()
        return {j: self.head_logits(hf[:, pos[j]], j).log_softmax(-1) for j in target_js}

    def forward(self, values, hidden, slots, no_pad=False):
        """The log-probabilities of every value of every predicted slot: [records, predicted positions of slots,
        MAX_CHOICES]. The batch's output layers run as one multiplication. Each is padded to MAX_CHOICES values, and a
        padded value gets a bias of minus infinity and therefore a probability of zero. The output layers of slots the
        batch's source lacks are not used, and the optimizer (AdamW) leaves them unchanged."""
        h = self.last_layer(values, hidden, slots, no_pad=no_pad)
        W, b = self.stacked_heads(predicted_of(slots))
        logits = torch.einsum('bjw,jcw->bjc', h[:, len(CONTEXT):], W) + b
        return logits.float().log_softmax(-1)

    def slot_probs(self, h, j):
        """For each record i, the probabilities of the values of predicted slot j[i], from its last-layer vector h[i].
        Only the output layers needed are run, in 32-bit arithmetic."""
        hf = h.float()
        out = hf.new_full((len(j), MAX_CHOICES), -math.inf)
        order = j.argsort(stable=True)
        counts = torch.bincount(j, minlength=len(PREDICTED)).tolist()
        for jj, sel in enumerate(torch.split(order, counts)):
            if counts[jj]:
                nc = _HEAD_LOC[jj][2]
                out[sel, :nc] = self.head_logits(hf[sel], jj)
        return out.log_softmax(-1).exp()

    def stacked_heads(self, pred_js):
        """The weights and biases of the given predicted slot indices, padded to MAX_CHOICES values and stacked."""
        pred_js = tuple(pred_js)
        grp_ids, perm, pad_mask, full_groups = _stack_meta(pred_js, self.head_w[0].device)
        if torch.is_grad_enabled():
            assert full_groups, 'partial head group in grad mode would apply AdamW weight decay to unused heads'
        W = torch.cat([self.head_w[g] for g in grp_ids], 0)[perm]
        b = torch.cat([self.head_b[g] for g in grp_ids], 0)[perm].masked_fill(pad_mask, -math.inf)
        return W, b


def read_log_probs(model, values, hidden, slots, target_js, no_pad=False):
    """Log-probabilities of the predicted slots target_js for packed values and hidden on slots, {j: [records,
    values of j]}. The last layer is finished only at the positions of target_js, and only their output layers run, in
    32-bit arithmetic. The answers are meant to match head_log_probs on the full last layer bit for bit."""
    pos = {j: len(CONTEXT) + k for k, j in enumerate(predicted_of(slots))}
    target_js = list(dict.fromkeys(target_js))
    hf = model.last_layer(values, hidden, slots, no_pad=no_pad, read=tuple(pos[j] for j in target_js)).float()
    return {j: model.head_logits(hf[:, k], j).log_softmax(-1) for k, j in enumerate(target_js)}


def log_probs_as(model, values, hidden, src, target_js, drop_slots=(), no_pad=False):
    """Runs the network on full-width records seen as source src (values [records, SLOTS] and hidden [records,
    PREDICTED], already in that source's view), running only the requested output heads target_js in float32 after
    last_layer. drop_slots lists SLOTS indices guaranteed absent (-1) on every row so they can be omitted without
    changing attention."""
    slots = SOURCE_SLOTS[src]
    if drop_slots:
        drop = set(drop_slots)
        slots = tuple(s for s in slots if s not in drop)
        assert all((len(CONTEXT) + j) not in drop for j in target_js), 'requested slot dropped'
    pv, ph = pack(values, hidden, slots)
    out = read_log_probs(model, pv, ph, slots, target_js, no_pad=no_pad)
    return lambda j: out[j]


def is_head_param(name):
    """Whether a SlotTransformer parameter name belongs to the output heads (kept in 32-bit during bf16 eval)."""
    return name.startswith(('head_w.', 'head_b.', 'heads.'))


@torch.no_grad()
def to_bf16_encoder(model):
    """Converts a model's embeddings and encoder to 16-bit (bfloat16) in place, keeping the output layers in 32-bit."""
    for name, p in model.named_parameters():
        if not is_head_param(name):
            p.data = p.data.to(torch.bfloat16)
    return model


@torch.no_grad()
def sync_bf16_encoder(dst, src):
    """Copies src's weights into dst with the embeddings and encoder in bfloat16 and the output layers in 32-bit."""
    for name, p_src in src.named_parameters():
        p_dst = dst.get_parameter(name)
        p_dst.data.copy_(p_src.data.to(torch.float32 if is_head_param(name) else torch.bfloat16))


def new_model(device):
    """A new network with the settings in settings.json, "network"."""
    # Keys that start with '_' are notes in settings.json, not network settings.
    network = {k: v for k, v in common.SETTINGS['network'].items() if not k.startswith('_')}
    return SlotTransformer(**network).to(device)


def _pack_state(state):
    """Converts canonical checkpoint keys heads.<j>.{weight,bias} into grouped head_w.<g>/head_b.<g>."""
    if 'head_w.0' in state:
        return state
    out = {k: v for k, v in state.items() if not k.startswith('heads.')}
    w0 = state['heads.0.weight']
    width, dtype, device = w0.shape[1], w0.dtype, w0.device
    for g, (_, js) in enumerate(_HEAD_GROUPS):
        w = torch.zeros(len(js), MAX_CHOICES, width, dtype=dtype, device=device)
        b = torch.zeros(len(js), MAX_CHOICES, dtype=dtype, device=device)
        for loc, j in enumerate(js):
            nc = _HEAD_LOC[j][2]
            w[loc, :nc] = state[f'heads.{j}.weight']
            b[loc, :nc] = state[f'heads.{j}.bias']
        out[f'head_w.{g}'] = w
        out[f'head_b.{g}'] = b
    return out


def _unpack_state(state):
    """Converts grouped head_w.<g>/head_b.<g> into canonical checkpoint keys heads.<j>.{weight,bias}."""
    out = {k: v for k, v in state.items() if not k.startswith(('head_w.', 'head_b.'))}
    for j in range(len(PREDICTED)):
        g, loc, nc = _HEAD_LOC[j]
        out[f'heads.{j}.weight'] = state[f'head_w.{g}'][loc, :nc].clone()
        out[f'heads.{j}.bias'] = state[f'head_b.{g}'][loc, :nc].clone()
    return out


def save_model(model, path):
    """Saves the network with its settings, band layout and slot list (using canonical per-head keys)."""
    torch.save({'state': _unpack_state(model.state_dict()), 'settings': model.settings, 'band_layout': BAND_LAYOUT,
                'slots': SLOTS}, path)


def load_model(device, path):
    """Loads a trained network. Its slots and band layout must match the current table's."""
    saved = torch.load(path, map_location=device)
    assert saved['slots'] == SLOTS, 'the slots changed since training'
    assert saved['band_layout'] == BAND_LAYOUT, 'the band edges changed since training'
    assert list(saved['band_layout']) == list(BAND_LAYOUT), 'the amounts\' order changed since training'
    model = SlotTransformer(**saved['settings']).to(device)
    model.load_state_dict(_pack_state(saved['state']))
    return model.eval()


# ---- Hiding values and computing the loss ----

def draw_hidden(values, generator):
    """Which values of each record are hidden. For each record a share u is drawn, uniform between 0 and 1, and
    ceil(u x n) of its n present slots are hidden at random (at least one)."""
    present = values[:, len(CONTEXT):] >= 0
    n_present = present.sum(1)
    share = 1 - torch.rand(len(values), generator=generator, device=values.device)
    n_hide = torch.ceil(share * n_present).clamp(min=1)
    scores = torch.rand(present.shape, generator=generator, device=values.device)
    scores[~present] = 2.0
    order = scores.argsort(1)
    rank = torch.empty_like(order)
    rank.scatter_(1, order, torch.arange(order.shape[1], device=values.device).expand_as(order))
    return (rank < n_hide[:, None]) & present


def slot_nll(log_probs, values):
    """For each predicted slot, minus the log of the probability the network gives to the true value."""
    target = values[:, len(CONTEXT):].clamp(min=0)
    return -log_probs.gather(2, target[..., None]).squeeze(2)


def masked_loss(model, values, weight, hidden, slots, denominator, no_pad=False):
    """The loss: the weighted sum over the hidden slots of minus the log-probability of the true value (the
    cross-entropy, in nats), divided by denominator."""
    nll = slot_nll(model(values, hidden, slots, no_pad=no_pad), values)
    w = weight[:, None] * hidden
    return (nll * w).sum() / denominator


def masked_sums(model, values, weight, hidden, slots):
    """The two sums behind masked_loss, over the hidden slots: the weighted cross-entropy and the weight."""
    nll = slot_nll(model(values, hidden, slots), values)
    w = weight[:, None] * hidden
    return (nll * w).sum(), w.sum()
