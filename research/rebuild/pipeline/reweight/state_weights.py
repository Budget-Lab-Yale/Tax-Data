"""State weights: helper functions for the integrated solve (state_joint.py), and two steps of their own.

--carry makes a projection year's state weights. Each record keeps the shares across the areas that it had in 2023,
and its weight in an area is its national weight in the projection year times that share. --check checks every year's
state weights file against the year's file: each record's area weights sum to its national weight, and each past
year's solve converged. See FEATURES.md, "State weights".
"""
import argparse
import json
import os

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

from shared import common

from reweight import state_targets as ST

# Historic Table 2's counts are rounded to the nearest 10. An error spread evenly over a width of 10 has a standard
# deviation of 10 / sqrt(12).
ROUNDING_SE = 10 / np.sqrt(12)
BASE_YEAR = 2023                   # the projection years carry this year's shares


# ---- Settings and the Forbes records ----

def say(*a):
    print(*a, flush=True)


def common_settings():
    """The run's settings "state_weights"."""
    return common.SETTINGS['state_weights']


def pins_of(df, year, areas):
    """For each record, the index of the area it is pinned to, or -1 if it is free. Only Forbes records are pinned: a
    Forbes record is put wholly in the area of its state of residence (state_targets.forbes_states)."""
    pin = np.full(len(df), -1, dtype=int)
    f = ST.forbes_states(df, year)
    if len(f):
        where = {a: k for k, a in enumerate(areas)}
        for row, st in f.items():
            if st:
                assert st in where, f'{year}: list record in {st}'
                pin[row] = where[st]
        n_free = int((f == '').sum())
        if n_free:
            say(f'{year}: {n_free} list records with no state on any list and no residence abroad, not pinned: '
                + ', '.join(df['forbes_uri'].to_numpy(object)[f.index[f == '']].astype(str)[:10]))
    return pin


# ---- Starting shares ----

def read_start(path, df):
    """state_start.py's chances of the 51 states [records, 51], in the file's record order, each row scaled to sum
    to 1."""
    z = np.load(path)
    idx = pd.Index(z['record_id']).get_indexer(df['record_id'].to_numpy())
    assert (idx >= 0).all(), f'{path}: {int((idx < 0).sum())} records of the file are not in the start'
    p = z['p'][idx].astype(float)
    assert np.isfinite(p).all() and (p >= 0).all()
    return p / p.sum(1, keepdims=True)


def cps_start(pi, group, ht2, areas):
    """Filers' starting shares across the areas. Other Areas and Puerto Rico start at their share of the IRS's returns
    in the record's AGI group. The network's chances pi of the 51 states are scaled to fill the rest. Example: in 2019,
    in the $25-50k group, the two hold 0.395% of returns, so a record with a 20.7% chance of California starts at 20.6%
    there."""
    v = ST.ht2_values(ht2, 'n_returns')[areas].to_numpy(float)       # [10, A]: each area's returns in each AGI group
    assert (v >= 0).all() and not np.isnan(v).any()
    s = v / v.sum(1, keepdims=True)
    p = np.zeros((len(group), len(areas)))
    other = [k for k, a in enumerate(areas) if a in ST.OTHER]
    rest = 1.0 - s[:, other].sum(1)
    p[:, :51] = pi * rest[group - 1][:, None]
    p[:, other] = s[group - 1][:, other]
    assert areas[:51] == ST.STATES
    return p


# ---- Standard errors and scores ----

# A cell smaller than CELL_FLOOR times the item's national total in the AGI group gets the standard error of a cell of
# that size, not of its own size. Without this floor, a tiny cell that the file cannot reach would cost as much as a
# miss in a large state.
CELL_FLOOR = 0.001
LIST_FULL = 0.9     # a cell where the Forbes records hold this share of the target or more has no target


def tolerances(tg, tolerance):
    """Each state target's standard error: the tolerance times the larger of the target and CELL_FLOOR times the item's
    national total in the group, both at the starting weights. For a count, the error from rounding the IRS's counts
    to the nearest 10 is added (the two combined as independent errors). Historic Table 2 has no sampling error, so the
    tolerance is a choice. Example, with a 2% tolerance: Connecticut's 2019 target of about $12.2 billion of wages in
    the $50-75k group has a standard error of about $244 million."""
    t = tg['target'].abs().to_numpy()
    total = (tg['target'] / tg['share']).abs().to_numpy()
    se = tolerance * np.maximum(t, CELL_FLOOR * total)
    cnt = (tg['kind'] == 'count').to_numpy()
    scale = np.abs(tg['target'].to_numpy() / tg['published'].to_numpy())
    return np.where(cnt, np.sqrt(se ** 2 + (ROUNDING_SE * scale) ** 2), se)


def heldout_cells(f, group, P, ht2, areas):
    """How well the state weights reproduce Iselin's nine held-out items (state_targets.HELD_OUT), by cell. One row per
    item, AGI group and area with a positive published value. The cell's target is the file's national total in the
    group times the area's share of the positive published values; reached is the file's amount in the area under the
    shares P; miss is the relative gap."""
    items = ST.HELD_OUT
    x = ST.item_vectors(f, items)
    w = f['weight'].to_numpy(float)
    rows = []
    for v in items:
        vals = ST.ht2_values(ht2, v)
        if vals is None:
            continue
        reach = None
        for g in range(1, 11):
            s = group == g
            if not (x[v][s] != 0).any():
                continue
            cells = vals.loc[g, areas]
            cells = cells[cells > 0]
            total = float((w[s] * x[v][s]).sum())
            if total <= 0 or not len(cells):
                continue
            sh = cells / cells.sum()
            a = [areas.index(c) for c in cells.index]
            reached = (w[s] * x[v][s]) @ P[s][:, a]
            rows.append(pd.DataFrame({'item': v, 'kind': ST.ITEMS[v][2], 'group': g, 'area': cells.index,
                                      'target': total * sh.to_numpy(), 'reached': reached}))
    d = pd.concat(rows, ignore_index=True)
    d['miss'] = (d['reached'] / d['target'] - 1).abs()
    return d


def score(d):
    """The scores of heldout_cells, in percent: the average miss over all cells; the dollar-weighted miss over the
    dollar items' cells, sum |reached - target| / sum target; the same over the count items' cells; and the first two
    for each item."""
    weighted = lambda c: 100 * float((c['reached'] - c['target']).abs().sum() / c['target'].abs().sum())
    out = {'cells': len(d), 'plain': 100 * float(d['miss'].mean()), 'dollar_weighted': weighted(d[d['kind'] == 'amount']),
           'return_weighted': weighted(d[d['kind'] == 'count'])}
    for v, c in d.groupby('item'):
        out[f'plain {v}'] = 100 * float(c['miss'].mean())
        out[f'weighted {v}'] = weighted(c)
    return out


def quality(f, P, areas):
    """How concentrated the shares are. Each area's effective number of records is (sum w q)^2 / sum (w q)^2, with w
    the national weight and q the record's share in the area: it is the number of equally weighted records that would
    give the same spread. Reports the smallest among the 51 states, and the share of records and of weight with more
    than 99% in one area."""
    w = f['weight'].to_numpy(float)
    wq = w[:, None] * P
    ess = wq.sum(0) ** 2 / (wq ** 2).sum(0)
    return {'smallest_state_effective_records': float(ess[:51].min()), 'state_with_smallest': areas[int(ess[:51].argmin())],
            'records_over_99pct_in_one_area': float((P.max(1) > 0.99).mean()), 'weight_over_99pct_in_one_area':
            float(w[P.max(1) > 0.99].sum() / w.sum())}


# ---- Writing and checking the state weights file ----

def write_long(path, ids, weights, P, areas):
    """Write the state weights file: id, state and weight, one row per record and area with a share above zero. The
    weight is the record's national weight times its share."""
    import pyarrow as pa
    import pyarrow.parquet as pq
    n, A = P.shape
    r, c = np.nonzero(P > 0)
    t = pa.table({'id': pa.array(ids[r]), 'state': pa.DictionaryArray.from_arrays(pa.array(c, pa.int8()), pa.array(areas)),
                  'weight': pa.array(weights[r] * P[r, c])})
    pq.write_table(t, path, compression='zstd', row_group_size=2_000_000)
    return len(r)


def _reduce_runs(ids, wt):
    """Sum weights over each contiguous run of identical record ids. Returns (run_ids, run_sums)."""
    n = len(ids)
    if n == 0:
        return ids[:0], np.empty(0, dtype=np.float64)
    starts = np.empty(n, dtype=bool)
    starts[0] = True
    np.not_equal(ids[1:], ids[:-1], out=starts[1:])
    idx = np.flatnonzero(starts)
    return ids[idx], np.add.reduceat(wt, idx)


def _sum_weights_by_id(path):
    """Read id and weight one Parquet row group at a time and sum each record's area weights, keeping peak memory to
    one row group instead of the full 24-million-row table. Combines adjacent runs across row-group boundaries, and
    sorts if any id appears in more than one run. Returns (unique_ids, totals, n_rows, file_weight)."""
    pf = pq.ParquetFile(path)
    chunk_ids, chunk_sums = [], []
    n_rows, file_weight = 0, 0.0
    for rg in range(pf.num_row_groups):
        t = pf.read_row_group(rg, columns=['id', 'weight'])
        ids = t['id'].to_numpy(zero_copy_only=False)
        wt = t['weight'].to_numpy(zero_copy_only=False).astype(np.float64, copy=False)
        del t
        if len(ids) == 0:
            continue
        n_rows += len(ids)
        file_weight += float(wt.sum())
        r_ids, r_sums = _reduce_runs(ids, wt)
        chunk_ids.append(r_ids)
        chunk_sums.append(r_sums)
    if n_rows == 0:
        return np.empty(0, dtype=np.int64), np.empty(0, dtype=np.float64), 0, 0.0
    all_ids = chunk_ids[0] if len(chunk_ids) == 1 else np.concatenate(chunk_ids)
    all_sums = chunk_sums[0] if len(chunk_sums) == 1 else np.concatenate(chunk_sums)
    run_ids, run_sums = _reduce_runs(all_ids, all_sums)
    if len(run_ids) <= 1 or len(np.unique(run_ids)) == len(run_ids):
        return run_ids, run_sums, n_rows, file_weight
    order = np.argsort(run_ids, kind='mergesort')
    u_ids, u_sums = _reduce_runs(run_ids[order], run_sums[order])
    return u_ids, u_sums, n_rows, file_weight


def _align_totals(tot_ids, tot_vals, w_ids, msg):
    """Verify tot_ids and w_ids have the exact same unique ids, and return tot_vals aligned to w_ids."""
    if len(tot_ids) == len(w_ids) and np.array_equal(tot_ids, w_ids):
        return tot_vals
    assert len(tot_ids) == len(w_ids) and pd.Index(w_ids).is_unique, msg
    idx = pd.Index(tot_ids).get_indexer(w_ids)
    assert (idx >= 0).all(), msg
    return tot_vals[idx]


def check_written(path, df, items_x):
    """Read the state weights file back and check it: every record's area weights sum to its national weight, and
    every item's national total is unchanged. Returns the largest errors and the file's size."""
    tot_ids, tot_vals, n_rows, file_weight = _sum_weights_by_id(path)
    w_ids = df['record_id'].to_numpy()
    w = df['weight'].to_numpy(float)
    tot = _align_totals(tot_ids, tot_vals, w_ids, f'{path}: the ids differ from the file')
    # Weights too small to divide by are left out of the relative error.
    rel = np.abs(tot - w) / np.where(w > 1e-300, w, np.inf)
    out = {'records': len(w), 'rows': n_rows, 'largest_share_sum_error': float(rel.max()) if len(rel) else float('nan'),
           'bytes': os.path.getsize(path), 'national_weight': float(w.sum()), 'file_weight': file_weight}
    worst = 0.0
    for v, x in items_x.items():
        a = float((w * x).sum())
        b = float((tot * x).sum())
        if a != 0:
            worst = max(worst, abs(b / a - 1))
    out['largest_item_total_error'] = worst
    return out


# ---- Projection years and the check of every year ----

def carry(a):
    """A projection year's state weights: each record's national weight times its 2023 shares, found by record id.
    Forbes records get new ids each year (their rank on the year's list), so they are pinned by forbes_uri instead.
    A Forbes record with no known state takes the spread of the year's pinned Forbes records across the areas. Any
    other record missing from the 2023 file stops the run."""
    year = a.year
    z = np.load(f'{a.out}/shares/shares_{BASE_YEAR}.npz')
    ids0, areas, P0 = z['record_id'], [str(x) for x in z['areas']], z['P']
    df = ST.read_file(f'{a.run}/{year}/tilt/y{year}/file_{year}.parquet')
    assert df['record_id'].is_unique and (df['weight'] >= 0).all()
    idx = pd.Index(ids0).get_indexer(df['record_id'].to_numpy())
    lst = df['billionaire'].to_numpy() == 1
    n_new = int(((idx < 0) & ~lst).sum())
    assert n_new == 0, f'{year}: {n_new} records neither on the list nor in the {BASE_YEAR} file'
    P = np.zeros((len(df), len(areas)))
    P[~lst] = P0[idx[~lst]]
    pin = pins_of(df, year, areas)
    pinned = lst & (pin >= 0)
    P[np.flatnonzero(pinned), pin[pinned]] = 1.0
    unpinned = lst & (pin < 0)
    if unpinned.any():
        d = np.bincount(pin[pinned], minlength=len(areas)) / pinned.sum()
        P[unpinned] = d
    os.makedirs(f'{a.out}/files', exist_ok=True)
    path = f'{a.out}/files/state_weights_{year}.parquet'
    assert not os.path.exists(path), f'{path} is already there'
    ids, wt = df['record_id'].to_numpy(), df['weight'].to_numpy(float)
    write_long(path, ids, wt, P, areas)
    items_x = ST.item_vectors(df, [v for v in ST.ITEMS])
    chk = check_written(path, df, items_x) | {'year': year, 'list_records': int(lst.sum()), 'list_pinned': int(pinned.sum()),
                                              'list_not_in_base': int((lst & (idx < 0)).sum()), 'newton_largest_group': 0,
                                              'newton_all_groups': 0, 'all_converged': True, 'carried_from': BASE_YEAR}
    say(json.dumps(chk))
    os.makedirs(f'{a.out}/checks', exist_ok=True)
    json.dump(chk, open(f'{a.out}/checks/check_{year}.json', 'w'), indent=1)


def check_all(a):
    """Check that every year has a state weights file, that each record's shares sum to 1, that national totals are
    unchanged, and that each past year's solve converged. A year that stopped within 10 times the stopping size is
    named in the log; a year beyond it stops the check. Writes checks/by_year.csv."""
    rows = []
    for y in [int(v) for v in a.years.split(',')]:
        f, c = f'{a.out}/files/state_weights_{y}.parquet', f'{a.out}/checks/check_{y}.json'
        r = dict(json.load(open(c)), file=os.path.exists(f)) if os.path.exists(c) else dict(year=y, file=os.path.exists(f))
        if r['file']:   # each file read back against the year file's national weights
            tot_ids, tot_vals, _, _ = _sum_weights_by_id(f)
            wf = pq.read_table(f'{a.run}/{y}/tilt/y{y}/file_{y}.parquet', columns=['record_id', 'weight'])
            w_ids = wf['record_id'].to_numpy(zero_copy_only=False)
            w_vals = wf['weight'].to_numpy(zero_copy_only=False).astype(np.float64, copy=False)
            tot_vals = _align_totals(tot_ids, tot_vals, w_ids, f'{y}: the ids differ')
            rel = np.abs(tot_vals - w_vals) / np.where(w_vals > 1e-300, w_vals, np.inf)
            r['largest_share_sum_error'] = float(rel.max()) if len(rel) else float('nan')
            r['weight_difference'] = float(tot_vals.sum() - w_vals.sum())
            r['records_under_1e-6'] = int((w_vals < 1e-6).sum())
        rows.append(r)
    d = pd.DataFrame(rows)
    d.to_csv(f'{a.out}/checks/by_year.csv', index=False)
    short = d[(d['all_converged'] == False) & d['within_near'].fillna(False).astype(bool)] if 'within_near' in d else d.iloc[:0]    # noqa: E712
    for _, r in short.iterrows():
        say(f"WARNING: {int(r['year'])} stopped short of the stopping size after {int(r['newton_largest_group'])} Newton steps, largest gradient {r['largest_gradient']:.2e}, "
            f"within 10 times the stopping size; the result is used")
    fin = d.drop(short.index)
    budget = int(common_settings()['newton_budget'])
    ok = {'every file there': bool(d['file'].all()), 'shares sum to 1 (largest error under 1e-9)': bool((d['largest_share_sum_error'] < 1e-9).all()),
          'national totals unchanged (largest error under 1e-9)': bool((d['largest_item_total_error'] < 1e-9).all()),
          f'every past year converged within {budget} Newton steps, or stopped short and is reported above': bool(fin['all_converged'].all() and (d['newton_largest_group'] <= budget).all())}
    say(json.dumps(ok, indent=1))
    say(f"largest share sum error {d['largest_share_sum_error'].max():.2e}; largest item total error {d['largest_item_total_error'].max():.2e}; "
        f"largest group's Newton steps {d['newton_largest_group'].max()}; largest year's, all groups {d['newton_all_groups'].max()}; bytes {d['bytes'].sum() / 1e9:.1f} GB in all")
    assert all(ok.values()), ok


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--run', required=True, help='the final folders: <run>/<year>/tilt/y<year>/file_<year>.parquet')
    ap.add_argument('--out', required=True, help='the output folder')
    ap.add_argument('--year', type=int, required=True)
    ap.add_argument('--carry', action='store_true', help='a projection year: the 2023 shares')
    ap.add_argument('--check', action='store_true', help='every year\'s file and check')
    ap.add_argument('--years', help='with --check: the years, comma-separated')
    a = ap.parse_args()
    assert a.check != a.carry, 'one of --carry and --check'
    return check_all(a) if a.check else carry(a)


if __name__ == '__main__':
    main()
