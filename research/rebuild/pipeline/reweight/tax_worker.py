"""Persistent subprocess worker for tax-simulator-gpu (called by reweight/taxes.py).

Starts once per year with the calculator's own Python, loads JAX and the year's tax law, and then processes
piece-by-piece requests read as JSON lines on stdin, replying with one JSON line per piece on the original stdout
file descriptor (every other print goes to stderr so logs never mix with replies).

Tied to tax-simulator-gpu commit d2fefb854207ac0ac1fd01dd260a7b4980fbe4a3: the post-processing below (claimed_*
columns, itemized_total_minus_four, wage marginal tax rates, and manifest fields) mirrors taxmodel.run.batch.main
at that commit. If settings taxes.commit is updated, verify that taxmodel.run.batch.main still matches.
"""
import gc
import json
import os
import sys
import time
import traceback

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

PINNED_COMMIT = 'd2fefb854207ac0ac1fd01dd260a7b4980fbe4a3'


def main():
    # Keep the original stdout descriptor for one-line JSON replies; send all other output to stderr.
    proto = os.fdopen(os.dup(1), 'w', buffering=1)
    os.dup2(2, 1)
    sys.stdout = sys.stderr

    year, seed, commit = int(sys.argv[1]), int(sys.argv[2]), sys.argv[3]
    if commit != PINNED_COMMIT:
        raise RuntimeError(f'tax_worker.py expects tax-simulator-gpu commit {PINNED_COMMIT}, got {commit}')

    t0 = time.time()
    import jax
    import taxmodel
    from taxmodel.config import check_toolchain
    from taxmodel.frame import build_frame, prepare
    from taxmodel.scenario import law_by_year, provenance
    from taxmodel.taxes import statutory_order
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
    law_values = {k: [float(v) for v in np.asarray(annual.frame_columns[k]).ravel()]
                  for k in B.MANIFEST_LAW_VALUES if k in annual.frame_columns}
    index_table = provenance.index_series()[1]
    devices = [str(d) for d in jax.devices()]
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
            t_req = time.time()
            src = req['src']
            rg = req.get('row_group')
            frame = pq.ParquetFile(src).read_row_group(rg).to_pandas() if rg is not None else pd.read_parquet(src)
            n = len(frame)
            if 'id' not in frame or not frame['id'].is_unique:
                raise ValueError(f'{src}: the id column is missing or not unique')
            missing = sorted(needed - set(frame.columns))
            if missing:
                raise ValueError(f'{src} lacks columns the chain reads: {missing}')
            unread = sorted(set(frame.columns) - needed - set(prepare.OVERLAPPING_COLUMNS) - {'id'})
            t1 = time.time()

            taxes, built, law = B.run_chain(frame, year, annual, builder, double_run, seed)
            out = {'id': frame['id'].to_numpy(np.int64)}
            for k, v in taxes.items():
                out[k] = np.asarray(v, dtype=np.float64)
            for k in B.FRAME_STEP_OUTPUTS:
                out[k] = np.asarray(built[k], dtype=np.float64)
            for name, source in (('claimed_medical', 'med_item_ded'),
                                 ('claimed_taxes', 'salt_item_ded'),
                                 ('claimed_interest', 'int_item_ded'),
                                 ('claimed_charity', 'char_item_ded')):
                out[name] = out[source].copy()
            out['claimed_other'] = out['casualty_item_ded'] + out['misc_item_ded'] + out['other_item_ded']
            out['itemized_total_minus_four'] = (out['item_ded'] - out['claimed_medical']
                                                - out['claimed_taxes'] - out['claimed_interest']
                                                - out['claimed_charity'])
            del taxes, built, law

            wi = float(req['wage_increment'])
            if wi > 0:
                raised = frame.copy()
                for c in ('wages', 'wages1'):
                    raised[c] = raised[c] + wi
                taxes_raised, _, _ = B.run_chain(raised, year, annual, builder, double_run, seed)
                for name, column in (('mtr_wages_iit', 'liab_iit_net'), ('mtr_wages_payroll', 'liab_pr')):
                    out[name] = (np.asarray(taxes_raised[column], np.float64) - out[column]) / wi
                del raised, taxes_raised

            nan = {k: int(np.isnan(v).sum()) for k, v in out.items() if k != 'id' and np.isnan(v).any()}
            cols = req.get('columns')
            out_df = pd.DataFrame({k: out[k] for k in cols} if cols is not None else out)
            del out, frame
            t2 = time.time()

            out_df.to_parquet(req['dst'], index=False)
            del out_df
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
