"""Persistent subprocess worker for tax-simulator-gpu (called by reweight/taxes.py).

Starts once per year with the calculator's own Python, loads JAX and the year's tax law, and then processes
piece-by-piece requests read as JSON lines on stdin, replying with one JSON line per piece on the original stdout
file descriptor (every other print goes to stderr so logs never mix with replies).

Tied to tax-simulator-gpu commit d2fefb854207ac0ac1fd01dd260a7b4980fbe4a3: both the input preparation (splitting
overlapping wages, attaching keyed random draws, and passing the valid-row mask, mirroring taxmodel.run.batch.run_chain)
and the post-processing below (claimed_* columns, itemized_total_minus_four, wage marginal tax rates, and manifest
fields, mirroring taxmodel.run.batch.main) match that commit. If settings taxes.commit is updated, verify that both
taxmodel.run.batch.run_chain and taxmodel.run.batch.main still match.
"""
import gc
import json
import os
import sys
import time
import traceback

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq

PINNED_COMMIT = 'd2fefb854207ac0ac1fd01dd260a7b4980fbe4a3'
DEFAULT_PAD_SIZE = 50_000
_WAGE_PIECES = ('wages1', 'wages2', 'tips1', 'tips2', 'ot1', 'ot2')


def _col_f64(table, name):
    col = table[name]
    if col.type != pa.float64():
        col = col.cast(pa.float64())
    return col.to_numpy(zero_copy_only=False)


def main():
    # Keep the original stdout descriptor for one-line JSON replies; send all other output to stderr.
    proto = os.fdopen(os.dup(1), 'w', buffering=1)
    os.dup2(2, 1)
    sys.stdout = sys.stderr

    year, seed, commit = int(sys.argv[1]), int(sys.argv[2]), sys.argv[3]
    pad_size = int(sys.argv[4]) if len(sys.argv) > 4 else DEFAULT_PAD_SIZE
    if commit != PINNED_COMMIT:
        raise RuntimeError(f'tax_worker.py expects tax-simulator-gpu commit {PINNED_COMMIT}, got {commit}')

    t0 = time.time()
    import jax
    import jax.numpy as jnp
    import taxmodel
    from taxmodel.config import check_toolchain
    from taxmodel.frame import build_frame, prepare
    from taxmodel.scenario import law_by_year, provenance
    from taxmodel.taxes import statutory_order
    from taxmodel.years import one_year
    from taxmodel.run import batch as B

    check_toolchain()
    where = os.path.realpath(taxmodel.__file__)
    print(f'taxmodel worker from {where}; jax {jax.__version__} on {jax.devices()}', flush=True)
    scenario = provenance.load_scenario([year], alternative=None)
    series = law_by_year.bind_annual_laws(scenario.values, scenario.years, scenario.law_table, [year])
    annual = series.by_year[0]
    double_run = statutory_order.charity_double_run_applies(annual.calculator)
    builder = build_frame.make_frame_builder(scenario.indexes, scenario.cluster_death_weight_cap)
    needed = (set(statutory_order.RECORD_COLUMNS) | set(statutory_order.ESTATE_RECORD_COLUMNS)
              | set(build_frame.FRAME_STEP_RECORD_COLUMNS))
    needed -= B.MADE_BY_THE_MODEL | set(prepare.DRAW_COLUMNS)
    overlap_drop = set(prepare.OVERLAPPING_COLUMNS) | {'id'}
    law_values = {k: [float(v) for v in np.asarray(annual.frame_columns[k]).ravel()]
                  for k in B.MANIFEST_LAW_VALUES if k in annual.frame_columns}
    index_table = provenance.index_series()[1]
    devices = [str(d) for d in jax.devices()]
    year_arr = jnp.asarray(float(year))
    valid_all_true = jnp.ones(pad_size, dtype=bool)
    tax_cols = []
    tax_idx = {}
    frame_cols = list(B.FRAME_STEP_OUTPUTS)

    # Compile the year's tax chain once at a fixed length (pad_size). Short pieces are padded with empty rows
    # (valid=False, filing_status=1, zero elsewhere) that the calculator ignores. Returning tuples rather than dicts
    # preserves the calculator's exact column order (JAX sorts dictionary keys alphabetically).
    @jax.jit
    def run_chain_jit(raw):
        law = one_year.law_read_for_each_household(annual, raw['filing_status'])
        built = builder(raw, law, year_arr, apply_adjusters=False)
        taxes = statutory_order.run_taxes(built, law.calculator, None, double_run=double_run)
        if not tax_cols:
            tax_cols.extend(taxes.keys())
            tax_idx.update({k: i for i, k in enumerate(tax_cols)})
        return tuple(taxes[k] for k in tax_cols), tuple(built[k] for k in frame_cols)

    def _pad_chunk(raw_np, s, e):
        m = e - s
        if m == pad_size:
            chunk = {k: jnp.asarray(v[s:e]) for k, v in raw_np.items()}
            chunk['valid'] = valid_all_true
            return chunk
        chunk = {}
        for k, v in raw_np.items():
            if k == 'id':
                arr = np.zeros(pad_size, dtype=np.int64)
            elif k == 'filing_status':
                arr = np.ones(pad_size, dtype=np.float64)
            else:
                arr = np.zeros(pad_size, dtype=np.float64)
            if m > 0:
                arr[:m] = v[s:e]
            chunk[k] = jnp.asarray(arr)
        val = np.zeros(pad_size, dtype=bool)
        if m > 0:
            val[:m] = True
        chunk['valid'] = jnp.asarray(val)
        return chunk

    def _run_raw(raw_np, ids, n, wi, wages_base1_raised):
        out = {'id': ids}
        mtr = {}
        for s in range(0, max(n, 1), pad_size):
            e = min(s + pad_size, n)
            m = e - s
            chunk = _pad_chunk(raw_np, s, e)
            tax_vals, frame_vals = run_chain_jit(chunk)
            if s == 0:
                for k in tax_cols:
                    out[k] = np.empty(n, dtype=np.float64)
                for k in frame_cols:
                    out[k] = np.empty(n, dtype=np.float64)
            for k, v in zip(tax_cols, tax_vals):
                out[k][s:e] = np.asarray(v, dtype=np.float64)[:m]
            for k, v in zip(frame_cols, frame_vals):
                out[k][s:e] = np.asarray(v, dtype=np.float64)[:m]
            del tax_vals, frame_vals

            if wi > 0:
                wb1 = wages_base1_raised[s:e]
                if m < pad_size:
                    wb1_pad = np.zeros(pad_size, dtype=np.float64)
                    if m > 0:
                        wb1_pad[:m] = wb1
                    wb1 = wb1_pad
                # The state-tax workaround step reads wages_base1, so the full chain runs again on the raised wages.
                tax_r, _ = run_chain_jit({**chunk, 'wages_base1': jnp.asarray(wb1)})
                if s == 0:
                    mtr['mtr_wages_iit'] = np.empty(n, dtype=np.float64)
                    mtr['mtr_wages_payroll'] = np.empty(n, dtype=np.float64)
                for name, column in (('mtr_wages_iit', 'liab_iit_net'), ('mtr_wages_payroll', 'liab_pr')):
                    mtr[name][s:e] = (np.asarray(tax_r[tax_idx[column]], np.float64)[:m] - out[column][s:e]) / wi
                del tax_r, wb1
            del chunk

        for name, source in (('claimed_medical', 'med_item_ded'),
                             ('claimed_taxes', 'salt_item_ded'),
                             ('claimed_interest', 'int_item_ded'),
                             ('claimed_charity', 'char_item_ded')):
            out[name] = out[source].copy()
        out['claimed_other'] = out['casualty_item_ded'] + out['misc_item_ded'] + out['other_item_ded']
        out['itemized_total_minus_four'] = (out['item_ded'] - out['claimed_medical']
                                            - out['claimed_taxes'] - out['claimed_interest']
                                            - out['claimed_charity'])
        if mtr:
            out.update(mtr)
        return out

    cache = {}
    setup_sec = round(time.time() - t0, 1)
    proto.write(json.dumps({'ready': True, 'setup': setup_sec}) + '\n')

    first_req = True
    for line in sys.stdin:
        line = line.strip()
        if not line:
            continue
        req = json.loads(line)
        if req.get('quit'):
            break
        try:
            if 'cache_drop' in req:
                ckey = req['cache_drop']
                for k in [k for k in cache if k[0] == ckey]:
                    del cache[k]
                gc.collect()
                proto.write(json.dumps({'ok': True}) + '\n')
                continue

            t_req = time.time()
            wi = float(req.get('wage_increment', 0.0))
            wages_base1_raised = None
            cache_use = req.get('cache_use')
            if cache_use is not None:
                assert wi == 0.0, 'cached runs do not support a nonzero wage_increment'
                entry = cache[(cache_use, int(req.get('piece', 0)))]
                for col, mult in (req.get('scale_factors') or {}).items():
                    entry['raw_np'][col] = entry['base'][col] * float(mult)
                raw_np, ids, n, unread, src = entry['raw_np'], entry['ids'], entry['n'], entry['unread'], entry['src']
                t1 = time.time()
            else:
                src = req['src']
                rg = req.get('row_group')
                table = pq.ParquetFile(src).read_row_group(rg) if rg is not None else pq.read_table(src)
                col_names = table.column_names
                col_set = set(col_names)
                if 'id' not in col_set:
                    raise ValueError(f'{src}: the id column is missing or not unique')
                ids = table['id'].to_numpy(zero_copy_only=False).astype(np.int64, copy=False)
                if not pd.Index(ids).is_unique:
                    raise ValueError(f'{src}: the id column is missing or not unique')
                n = len(ids)
                missing = sorted(needed - col_set)
                if missing:
                    raise ValueError(f'{src} lacks columns the chain reads: {missing}')
                unread = sorted(col_set - needed - set(prepare.OVERLAPPING_COLUMNS) - {'id'})
                missing_w = [c for c in _WAGE_PIECES if c not in col_set]
                if missing_w:
                    raise ValueError(f'{year} Tax-Data cannot be split into wage pieces: it has no ' + ', '.join(missing_w))

                wages1, wages2 = _col_f64(table, 'wages1'), _col_f64(table, 'wages2')
                tips1, tips2 = _col_f64(table, 'tips1'), _col_f64(table, 'tips2')
                ot1, ot2 = _col_f64(table, 'ot1'), _col_f64(table, 'ot2')
                wages_base1 = wages1 - tips1 - ot1
                wages_base2 = wages2 - tips2 - ot2
                if (wages_base1 < 0).any() or (wages_base2 < 0).any():
                    prepare.warn_on_negative_base_wages(pd.Series(ids), pd.Series(wages_base1), pd.Series(wages_base2), year)
                if wi > 0:
                    wages_base1_raised = (wages1 + wi) - tips1 - ot1

                draws = prepare.keyed_draws(ids, seed=seed)
                if not np.array_equal(draws['id'].to_numpy(np.int64), ids):
                    raise RuntimeError('keyed_draws id order mismatch')

                raw_np = {c: _col_f64(table, c) for c in col_names if c not in overlap_drop}
                raw_np['wages_base1'] = wages_base1
                raw_np['wages_base2'] = wages_base2
                for c in prepare.DRAW_COLUMNS:
                    raw_np[c] = draws[c].to_numpy(np.float64)
                raw_np['id'] = ids
                del table, draws, wages1, wages2, tips1, tips2, ot1, ot2

                cache_store = req.get('cache_store')
                if cache_store is not None:
                    scale_cols = req.get('cache_scale_cols') or ()
                    cache[(cache_store, int(req.get('piece', 0)))] = {
                        'raw_np': raw_np,
                        'base': {c: raw_np[c].copy() for c in scale_cols},
                        'ids': ids,
                        'n': n,
                        'unread': unread,
                        'src': src,
                    }
                t1 = time.time()

            out = _run_raw(raw_np, ids, n, wi, wages_base1_raised)
            if cache_use is None and req.get('cache_store') is None:
                del raw_np
            del wages_base1_raised

            nan = {k: int(np.isnan(v).sum()) for k, v in out.items() if k != 'id' and np.isnan(v).any()}
            cols = req.get('columns')
            out_table = pa.table({k: out[k] for k in cols} if cols is not None else out)
            del out
            t2 = time.time()

            pq.write_table(out_table, req['dst'])
            del out_table
            if cache_use is None and req.get('cache_store') is None:
                gc.collect()

            man = {'commit': commit, 'taxmodel_from': where, 'jax': jax.__version__,
                   'devices': devices, 'law_year': year, 'alternative': None,
                   'draw_seed': seed, 'records': n, 'input': os.path.realpath(src),
                   'charity_double_run': bool(double_run), 'index_table': index_table,
                   'law_values_by_filing_status': law_values, 'wage_increment': wi, 'law_sections': [],
                   'columns_supplied_not_read': unread, 'missing_values_in_outputs': nan,
                   'seconds': {'setup': setup_sec if first_req else round(t1 - t_req, 1),
                               'frame steps and taxes': round(t2 - t1, 1)}}
            first_req = False
            if req.get('write_manifest'):
                man['input_sha256'] = B.file_sha256(src)
                with open(f"{req['dst']}.manifest.json", 'w') as fh:
                    json.dump(man, fh, indent=1)
            proto.write(json.dumps({'ok': True, 'manifest': man}) + '\n')
        except Exception as e:
            traceback.print_exc(file=sys.stderr)
            proto.write(json.dumps({'ok': False, 'error': f'{type(e).__name__}: {e}'}) + '\n')


if __name__ == '__main__':
    main()
