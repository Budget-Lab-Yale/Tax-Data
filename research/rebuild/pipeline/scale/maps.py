"""The dollar maps of one target year.

Every amount in the training table is stored as a band (a range of dollars). The network generates bands, not dollars.
A dollar map lists, for each band of each amount, the dollar values of the real records in that band. When a record is
generated, its dollar amount is drawn from the values listed for its band. The maps are in target-year dollars: each
value is grown from its source year to the target year by its item's growth line. A band that has no records in the
source gets one value taken from the band's edge.

This stage writes one map for the PUF, one for each SCF wave, and one for each year of the CEX, CPS and SIPP, to
data/maps, together with the growth factors used. FEATURES.md, "4. Scaling to the target year", "Dollars in the target
year", describes the growth lines.
"""
import json
import os

import numpy as np
import pandas as pd

from prep import build_table as BT
from shared import common
from shared import growth as GR
from shared.common import PUF_YEAR, TARGET_YEAR


# ---- Building one map ----

def fill_value(edge, band):
    """The map value for a band that has no records, and the rule used.

    - A loss band of an item with no losses in the data gets zero.
    - A loss band beyond the bands an item with few losses uses gets the item's least negative cut.
    - A band whose two edges are equal holds a single value (a lump) and gets that value.
    - Any other band gets its outer edge: the upper edge for positive amounts and the lower edge for losses. The top
      and bottom bands have no outer edge and get their inner edge."""
    pos0 = edge['n_bands'] - (len(edge['positive']['cuts']) + 1)
    n_neg = pos0 - 1
    k = edge['negative']['bands_used']
    if 1 <= band <= n_neg and k == 0:
        return 0.0, 'no negatives in data: zero'
    if 1 <= band <= n_neg and band > k:        # an item with few losses uses fewer than n_neg loss bands
        c = edge['negative']['cuts']
        return (float(c[-1]) if c else -1.0), "loss band beyond this item's loss bands: its least negative cut"
    n_neg = k if 1 <= band <= n_neg else n_neg
    if band >= pos0:
        cuts, i = edge['positive']['cuts'], band - pos0
        lo, hi = (cuts[i - 1] if i >= 1 else 0.0), (cuts[i] if i < len(cuts) else None)
    else:
        cuts = edge['negative']['cuts']
        lo, hi = (cuts[band - 2] if band >= 2 else None), (cuts[band - 1] if band < n_neg else 0.0)
    if lo is not None and lo == hi:
        return float(lo), 'empty band: lump value at its cut'
    own, other = (hi, lo) if band >= pos0 else (lo, hi)
    return float(own if own is not None else other), 'no records in this subset: band edge'


def build_map(df, edges, source, variables, year=PUF_YEAR):
    """The map of one source and year, in that year's dollars: one row per record and variable, with the record's band,
    value and weight, plus one filled row for each band that has no records. Sorted by variable, band and value."""
    rows = []
    for v in variables:
        x, b, w = df[v].to_numpy(float), df[f'{v}_band'].to_numpy(), df['weight'].to_numpy(float)
        ok = b >= 0
        m = pd.DataFrame({'variable': v, 'band': b[ok], 'value': x[ok], 'weight': w[ok], 'filled': False,
                          'rule': 'real records'})
        edge = edges[f'{source}/{year}/{v}']
        fills = [dict(zip(['value', 'rule'], fill_value(edge, k)), variable=v, band=k, weight=1.0, filled=True)
                 for k in sorted(set(range(edge['n_bands'])) - set(m['band']))]
        rows += [m, pd.DataFrame(fills, columns=m.columns)]
    return pd.concat(rows, ignore_index=True).sort_values(['variable', 'band', 'value'], kind='stable') \
        .reset_index(drop=True)


def cap_scf_map(m, base, wave):
    """The wave's dollar map, with each item listed in settings dollars.scf_caps held to the given percentile among
    the wave's holders (weighted, in the wave's own dollars). Only the map changes. The training table and its bands
    do not change."""
    for v, q in common.SETTINGS['dollars'].get('scf_caps', {}).items():
        x, w = base[v].to_numpy(float), base['weight'].to_numpy(float)
        assert np.isfinite(x).all(), f'SCF wave {wave}: {v} missing or not finite'
        h = x > 0
        assert h.any(), f'SCF wave {wave}: no holders of {v}'
        order = np.argsort(x[h], kind='stable')
        xs, cw = x[h][order], np.cumsum(w[h][order]) / w[h].sum()
        cap = float(xs[min(np.searchsorted(cw, q), len(xs) - 1)])
        r = (m['variable'] == v).to_numpy() & (m['value'].to_numpy(float) > cap)
        common.say(f'SCF wave {wave}: {v} held to ${cap:,.0f} (the {q:.1%} point among holders); '
                   f'{int(r.sum())} map values lowered, the largest ${m.loc[r, "value"].max() if r.any() else 0:,.0f}')
        m.loc[r, 'value'] = cap
    return m


# ---- Growth of the SCF's balance sheet between waves ----

def scf_growth(scf, y_from, y_to):
    """Each balance-sheet item's growth per tax unit from the SCF wave of income year y_from to the wave of income year
    y_to, as a dict. The growth is the ratio of the two waves' weighted means per tax unit, over all units and
    implicates, zeros included. It therefore combines the change in prices and the change in holdings. An item whose
    growth line names 'scf net worth per unit between waves' (inheritances) grows with net worth per tax unit."""
    out = {}
    if 'net_worth' not in scf:
        scf = scf.assign(net_worth=scf_net_worth(scf))
    for v in BT.SCF_AMOUNTS:
        if v in BT.SCF_RATIOS:
            # The mortgage's share of the home's value is not grown between waves (the mortgage moves with the home).
            # After the last wave it changes so that the home and the mortgage each follow their own Z.1 series.
            last = max(int(y) for y in scf['year'].unique()) + 1
            a, b = max(last, y_from + 1), max(last, y_to + 1)
            out[v] = (GR.scf_extension(a, b, 'value.primary_mortgage') /
                      GR.scf_extension(a, b, 'value.primary_home')) if v == 'w_primary_ltv' else 1.0
            continue
        src = GR.line(v)['source']
        by = 'net_worth' if isinstance(src, dict) and src.get('series') == 'scf net worth per unit between waves' else v
        mean = {y: scf_mean(scf, by, y) for y in (y_from, y_to)}
        # A mean at or below zero (possible for unrealized gains) gives no factor (NaN).
        out[v] = mean[y_to] / mean[y_from] if mean[y_from] > 0 and mean[y_to] > 0 else np.nan
    return out


def scf_net_worth(scf):
    """The net worth of each SCF row: the 14 assets less the 6 debts. The home mortgage is the row's ratio of mortgage
    to home value times the home's value."""
    nw = np.zeros(len(scf))
    for c, sign in BT.NET_WORTH_PARTS.items():
        x = (scf['w_primary_ltv'] * scf['value.primary_home']) if c == 'value.primary_mortgage' else scf[c]
        nw = nw + sign * x.to_numpy(float)
    assert not np.isnan(nw).any(), 'SCF net worth: a balance-sheet item missing'
    return nw


def _wave_mean(scf, v, y):
    """The weighted mean of item v in the SCF wave of income year y."""
    d = scf[scf.year == y]
    assert len(d), f'no SCF wave of income year {y}'
    if v in BT.SCF_NOT_ASKED:     # only the units asked; for the others the item is missing by design, not zero
        d = d[d[v].notna()]
    assert not d[[v, 'weight']].isna().any().any(), f'SCF {y}: {v} or the weight missing on some unit'
    return float(np.average(d[v].to_numpy(float), weights=d['weight'].to_numpy(float)))


def scf_mean(scf, v, y):
    """The SCF's weighted mean per tax unit of item v in income year y.

    - In a year with a wave: that wave's mean.
    - Between two waves: the geometric interpolation of the two waves' means (arithmetic if either is at or below zero).
    - After the last wave: the last wave's mean, grown by the item's Financial Accounts (Z.1) series per person
      (growth.scf_extension). The wave of income year y is interviewed in year y + 1, and its balance sheets are values at
      the interview. This growth therefore runs between the years after the income years."""
    have = sorted(int(x) for x in scf['year'].unique())
    if y in have:
        return _wave_mean(scf, v, y)
    lo, hi = max([w for w in have if w < y], default=None), min([w for w in have if w > y], default=None)
    assert lo is not None, f'SCF: income year {y} is before the first wave ({have[0]})'
    if hi is None:
        return _wave_mean(scf, v, lo) * GR.scf_extension(lo + 1, y + 1, v)
    a, b, lam = _wave_mean(scf, v, lo), _wave_mean(scf, v, hi), (y - lo) / (hi - lo)
    return a ** (1 - lam) * b ** lam if a > 0 and b > 0 else a + lam * (b - a)


def scf_units_at(scf, y):
    """The SCF's number of tax units (the sum of weights) in income year y, interpolated between waves as in
    scf_mean. After the last wave it grows with the Social Security area population."""
    have = sorted(int(x) for x in scf['year'].unique())
    n = lambda w: float(scf.loc[scf.year == w, 'weight'].sum())
    if y in have:
        return n(y)
    lo, hi = max([w for w in have if w < y], default=None), min([w for w in have if w > y], default=None)
    assert lo is not None, f'SCF: income year {y} is before the first wave ({have[0]})'
    if hi is None:
        return n(lo) * GR.population(y + 1) / GR.population(lo + 1)
    lam = (y - lo) / (hi - lo)
    return n(lo) ** (1 - lam) * n(hi) ** lam


# ---- Growing a map to the target year ----

def grown(m, g):
    """The map m with every value multiplied by its variable's factor in g. g is a dict of variable: (factor for
    positive values, factor for negative values). Zeros stay zero."""
    x = m['value'].to_numpy(float)
    fp = m['variable'].map({v: f[0] for v, f in g.items()}).to_numpy(float)
    fn = m['variable'].map({v: f[1] for v, f in g.items()}).to_numpy(float)
    assert np.isfinite(fp).all() and np.isfinite(fn).all(), 'a map variable with no growth factor'
    return m.assign(value=np.where(x > 0, x * fp, np.where(x < 0, x * fn, x)))


def puf_target_map(m_puf, pside, edges, y=TARGET_YEAR):
    """The map of the PUF year with every value grown to year y by its item's growth line, positive and negative values
    each by their own factor. This year's short-term and long-term nets have no factor of their own: each real
    record's grown net is its grown kg_st or kg_lt plus its grown carryover (build_table.grown), kept in the record's
    2015 band; a band with no real record keeps its filled value grown by the net's line. pside holds the PUF rows of
    the training table, edges the band edges. Returns the map and the factors."""
    g = {v: BT.growth(v, y) for v in BT.PUF_AMOUNTS}
    g.update({v: (1.0, 1.0) for v in BT.PUF_SHARES if v in set(m_puf['variable'])})   # a share is not grown
    bad = {k: f for k, f in g.items() if not all(np.isfinite(x) and x > 0 for x in f)}
    assert not bad, f'growth factors missing or not positive (growth.yaml): {bad}'
    out = grown(m_puf, g)
    parts = [p for p in BT.KG_TY_PARTS if p in set(m_puf['variable'])]
    if not parts or y == PUF_YEAR:
        return out, g
    need = sorted({q for p in parts for q in BT.COMPUTED[p]})
    rec = BT.grown(pside[need + [f'{p}_band' for p in parts] + ['weight']].assign(**{p: pside[p] for p in parts}), y,
                   columns=need)
    real = build_map(rec, edges, 'puf', parts)
    real = real[~real['filled'].to_numpy(bool)]
    filled = out[out['variable'].isin(parts).to_numpy() & out['filled'].to_numpy(bool)]
    assert set(map(tuple, filled[['variable', 'band']].to_numpy().tolist())) == \
        set(map(tuple, m_puf.loc[m_puf['variable'].isin(parts).to_numpy() & m_puf['filled'].to_numpy(bool),
                                 ['variable', 'band']].to_numpy().tolist())), 'the filled bands of this year\'s nets moved'
    out = pd.concat([out[~out['variable'].isin(parts).to_numpy()], real, filled], ignore_index=True) \
        .sort_values(['variable', 'band', 'value'], kind='stable').reset_index(drop=True)
    return out, g


# ---- The year's maps ----

def build_maps(t, edges):
    """Writes every map of the target year. t is the training table and edges its band edges."""
    # 1. Check that every dollar item has a growth line for the year.
    os.makedirs(common.MAPS, exist_ok=True)
    GR.check(TARGET_YEAR)

    # 2. The PUF: its map in the PUF year's dollars, and the same map grown to the target year. The shares in
    #    PUF_SHARES keep the PUF's own values for every source.
    pside = t[t.source == 'puf'].reset_index(drop=True)
    m_puf = build_map(pside, edges, 'puf', BT.PUF_AMOUNTS + BT.PUF_SHARES)
    m_puf.to_parquet(f'{common.MAPS}/map_puf_{PUF_YEAR}.parquet', index=False)
    m_target, g = puf_target_map(m_puf, pside, edges)
    m_target.to_parquet(f'{common.MAPS}/map_puf_{TARGET_YEAR}.parquet', index=False)
    # 3. The balance sheet: one map per SCF wave, from the wave's own records and band edges, with each item grown per
    #    tax unit to the target year's wave. Generation draws each record's balance sheet from one wave and uses that
    #    wave's map.
    scf = t[t.source == 'scf']
    rows = []
    for y in sorted(scf['year'].unique()):
        base = scf[scf.year == y].reset_index(drop=True)
        f = scf_growth(scf, y, TARGET_YEAR - 1)
        rows += [{'wave': int(y) + 1, 'income year': int(y), 'variable': v, 'factor to the target year': f[v]}
                 for v in BT.SCF_AMOUNTS]
        no_factor = [v for v, x in f.items() if not np.isfinite(x)]
        if no_factor:   # the wave cannot be put in target-year dollars; generation stops if the year's mix uses it
            common.say(f'SCF wave {int(y) + 1}: NO MAP for {TARGET_YEAR}; a mean per unit at or below zero in '
                       f'{no_factor}')
            continue
        m = build_map(base, edges, 'scf', BT.SCF_AMOUNTS, year=y)
        m = cap_scf_map(m, base, int(y) + 1)
        m['value'] = m['value'].to_numpy(float) * m['variable'].map(f).to_numpy(float)
        assert not m['value'].isna().any(), f'SCF {y}: a map value with no growth factor'
        m.to_parquet(f'{common.MAPS}/map_scf_wave{int(y) + 1}_{TARGET_YEAR}.parquet', index=False)
    pd.DataFrame(rows).to_csv(f'{common.MAPS}/scf_growth_factors.csv', index=False)
    common.say('SCF balance sheet, growth per tax unit to the target year\'s wave, by wave:\n'
               + pd.DataFrame(rows).pivot(index='variable', columns='wave', values='factor to the target year')
               .to_string(float_format=lambda x: f'{x:.4f}'))
    # 4. The CEX consumption categories, the amounts only the CPS has, and the SIPP's tips: a map of each survey's
    #    generation year, and the same map grown to the target year by each item's growth line. Then the factor table
    #    and the maps of every other survey year in the year's mix.
    for src, sec, amounts in [('cex', BT.CX, BT.CEX_AMOUNTS), ('cps', BT.CP, BT.CPS_AMOUNTS), ('sipp', BT.SP, BT.SIPP_AMOUNTS)]:
        yg = sec['generation_year']
        m = build_map(t[(t.source == src) & (t.year == yg)].reset_index(drop=True), edges, src, amounts, year=yg)
        m.to_parquet(f'{common.MAPS}/map_{src}_{yg}.parquet', index=False)
        gs = {v: (GR.between(v, yg, TARGET_YEAR),) * 2 for v in amounts}
        g.update(gs)
        grown(m, gs).to_parquet(f'{common.MAPS}/map_{src}_{TARGET_YEAR}.parquet', index=False)
    pd.DataFrame([{'variable': v, 'factor, positive values': fp, 'factor, negative values': fn}
                  for v, (fp, fn) in g.items()]).to_csv(f'{common.MAPS}/growth_factors.csv', index=False)
    build_year_maps(t, edges)


def build_year_maps(t, edges):
    """One map for each year of the CEX, the CPS and the SIPP in the target year's survey mix: that year's records,
    grown to the target year by each item's growth line. The CPS's childcare expenses and the SIPP's tips grow with
    wages per return with wages, because no series measures them per tax unit."""
    rows = []
    for src, amounts in [('cex', BT.CEX_AMOUNTS), ('cps', BT.CPS_AMOUNTS), ('sipp', BT.SIPP_AMOUNTS)]:
        for y in BT.mix_years(src):
            m = build_map(t[(t.source == src) & (t.year == y)].reset_index(drop=True), edges, src, amounts, year=y)
            gs = {v: (GR.between(v, y, TARGET_YEAR),) * 2 for v in amounts}
            rows += [{'survey': src, 'year': y, 'variable': v, 'factor to the target year': f[0]} for v, f in gs.items()]
            grown(m, gs).to_parquet(f'{common.MAPS}/map_{src}_from{y}_to{TARGET_YEAR}.parquet', index=False)
    f = pd.DataFrame(rows)
    f.to_csv(f'{common.MAPS}/survey_year_growth_factors.csv', index=False)
    common.say('CEX, CPS and SIPP maps by year, growth factor to the target year (wages per return for the CPS and SIPP '
               'dollars):\n' + f.pivot_table(index=['survey', 'variable'], columns='year', values='factor to the target year')
               .to_string(float_format=lambda x: f'{x:.4f}'))


def main():
    """Builds the target year's dollar maps from the training table and band edges that already exist. The table is
    not rebuilt, and the networks trained on it remain valid."""
    t = pd.read_parquet(common.TABLE)
    edges = json.load(open(common.EDGES))
    build_maps(t, edges)
    common.say(f'maps for {TARGET_YEAR} written to {common.MAPS}')


if __name__ == '__main__':
    main()
