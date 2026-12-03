"""Each record's federal income and payroll taxes under the target year's law.

The taxes come from the batch command of tax-simulator-gpu, the Budget Lab's tax calculator, run on a pinned copy of
its code. They are computed on the start, before the reweighting, and joined to the file by record id as the calc_*
columns. The reweighting changes only the weights, and the taxes remain correct after it.

Three rules are applied before the final calculator run, each using the calculator's results:

1. Adjustments to income that the year's law has repealed are set to zero.
2. Taxable refunds of state income tax are kept only on returns that itemize, and only as far as the tax benefit rule
   allows.
3. Each Schedule A category's inputs are scaled by one factor so that the dollars per claiming return match SOI
   Table 2.1 (the "greedy Schedule A step").

Writes the calculator's inputs and outputs and taxes_summary.md to the year's tilt folder, under taxes/. FEATURES.md,
"5. Reweighting", "Taxes from the calculator", describes the rules.
"""
import json
import os
import subprocess

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq

from shared import common
from shared import dollars as D

S = common.SETTINGS['taxes']

# The columns joined to the file. Each entry is: the file's column, then (the calculator's column or a formula on its
# columns, and what the column means). Each file column is the calculator's own name with calc_ in front, which marks
# it as computed rather than drawn.
OUTPUTS = {
    'calc_claimed_medical': ('claimed_medical', 'medical deductions on itemizers'),
    'calc_claimed_taxes': ('claimed_taxes', 'taxes paid deductions on itemizers'),
    'calc_claimed_interest': ('claimed_interest', 'interest deductions on itemizers'),
    'calc_claimed_charity': ('claimed_charity', 'charitable deductions on itemizers'),
    'calc_itemized_total_minus_four': ('itemized_total_minus_four', 'itemized deductions less the four named categories'),
    'calc_agi': ('agi', 'adjusted gross income as the calculator computes it'),
    'calc_itemizing': ('itemizing', '1 if the return itemizes (itemized deductions above the standard deduction)'),
    'calc_item_ded': ('item_ded', 'itemized deductions after the law\'s limits, whether or not the return itemizes'),
    'calc_item_ded_claimed': ('item_ded x itemizing', 'itemized deductions claimed: on itemizing returns only'),
    'calc_std_ded': ('std_ded', 'the standard deduction the return is entitled to'),
    'calc_qbi_ded': ('qbi_ded', 'the qualified business income deduction'),
    'calc_txbl_inc': ('txbl_inc', 'taxable income'),
    'calc_liab_bc': ('liab_bc', 'income tax before credits: regular tax, AMT and excess advance premium tax credit '
                                'repaid (SOI Table 1.4\'s line)'),
    'calc_liab_amt': ('liab_amt', 'alternative minimum tax'),
    'calc_ctc_nonref': ('ctc_nonref', 'child tax credit and credit for other dependents, the nonrefundable part'),
    'calc_ctc_ref': ('ctc_ref', 'additional child tax credit (the refundable part)'),
    'calc_ed_nonref': ('ed_nonref', 'education credits used against tax (lifetime learning and the nonrefundable part of '
                                    'the American opportunity credit)'),
    'calc_ed_ref': ('ed_ref', 'the refundable part of the American opportunity credit'),
    'calc_cdctc_nonref': ('cdctc_nonref', 'credit for child and dependent care, used against tax'),
    'calc_savers_nonref': ('savers_nonref', 'retirement savings contributions credit, used against tax'),
    # Itemizers' gifts to charity, in cash and other than cash, as reported on Schedule A before the deduction's
    # limits. They are for Table 2.1's targets, and compute sets them from the calculator's input and itemizing flag.
    'calc_char_cash_itemizers': ('input char_cash x itemizing', 'cash gifts to charity on itemizing returns, as reported'),
    'calc_char_noncash_itemizers': ('input char_noncash x itemizing', 'gifts to charity other than cash on itemizing returns, as reported'),
    'calc_eitc': ('eitc', 'earned income tax credit, all of it (refundable and used against tax)'),
    'calc_nonref': ('nonref', 'nonrefundable credits used'),
    'calc_ref': ('ref', 'refundable credits'),
    'calc_liab_after_credits': ('liab_bc - nonref - ref_iit', 'income tax after credits (SOI Table 3.3\'s line: '
                                'before credits less nonrefundable credits and the refundable credits used against '
                                'tax)'),
    'calc_liab_niit': ('liab_niit', 'net investment income tax'),
    'calc_liab_iit': ('liab_iit', 'total income tax: after credits plus the net investment income tax (SOI Table '
                                  '3.3\'s "total income tax")'),
    'calc_liab_iit_net': ('liab_iit_net', 'income tax less every refundable credit (negative for a net refund)'),
    'calc_liab_seca': ('liab_seca', 'self-employment tax'),
    'calc_liab_pr': ('liab_pr', 'payroll tax, Social Security and Medicare, both halves, employees and the '
                                'self-employed'),
    'calc_mtr_wages_iit': ('mtr_wages_iit', 'marginal rate of income tax after every credit on the primary earner\'s '
                                            'wages (settings taxes.wage_increment dollars more)'),
    'calc_mtr_wages_payroll': ('mtr_wages_payroll', 'marginal rate of payroll tax on the primary earner\'s wages'),
}


# ---- Running the calculator ----

def lib():
    """The folder of the pinned copy of tax-simulator-gpu."""
    return f'{common.OUT}/lib/tax-simulator-gpu_{S["commit"][:12]}'


def pin():
    """The pinned copy of tax-simulator-gpu at the commit in settings taxes.commit. It is written once from the
    repository with git archive, and its commit is checked on every run. Returns its folder."""
    path = lib()
    stamp = f'{path}/PINNED_COMMIT'
    if not os.path.exists(stamp):
        os.makedirs(path, exist_ok=True)
        archive = subprocess.run(['git', '-C', S['repo'], 'archive', S['commit']], check=True, capture_output=True)
        subprocess.run(['tar', '-x', '-C', path], input=archive.stdout, check=True)
        with open(stamp, 'w') as fh:
            fh.write(S['commit'] + '\n')
    got = open(stamp).read().strip()
    assert got == S['commit'], f'{path} holds commit {got}, settings taxes.commit says {S["commit"]}'
    return path


WORKER_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'tax_worker.py')
PINNED_WORKER_COMMIT = 'd2fefb854207ac0ac1fd01dd260a7b4980fbe4a3'


class _BatchWorker:
    """One persistent tax-simulator-gpu worker process for the year: loads Python, JAX and the year's law once and
    serves piece-by-piece requests over stdin/stdout JSON lines."""

    def __init__(self, path, year):
        self.path, self.year = path, int(year)
        self.proc = None

    def __enter__(self):
        assert S['commit'] == PINNED_WORKER_COMMIT, (
            f'tax_worker.py mirrors taxmodel.run.batch.main at commit {PINNED_WORKER_COMMIT}, '
            f'not settings taxes.commit {S["commit"]}')
        env = {k: v for k, v in os.environ.items() if k not in ('PYTHONPATH', 'LD_LIBRARY_PATH', 'PYTHONHOME')}
        env.update(PYTHONPATH=f'{self.path}/src', PYTHONUNBUFFERED='1', JAX_PLATFORMS='cpu')
        pad_size = max(1, int(S['records_per_piece']) // 2) if S.get('records_per_piece') else 50_000
        cmd = [S['python'], WORKER_PATH, str(self.year), str(S['draw_seed']), S['commit'], str(pad_size)]
        common.say(f'taxes: starting persistent calculator worker for {self.year} ({S["commit"][:12]})')
        self.proc = subprocess.Popen(cmd, cwd=self.path, env=env, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                     text=True, bufsize=1)
        try:
            line = self.proc.stdout.readline()
            if not line:
                self.proc.wait()
                raise RuntimeError(f'tax calculator worker exited during startup (code {self.proc.returncode})')
            msg = json.loads(line)
            if not msg.get('ready'):
                raise RuntimeError(f'tax calculator worker unexpected startup reply: {msg}')
        except Exception:
            if self.proc.poll() is None:
                self.proc.kill()
                self.proc.wait()
            self.proc = None
            raise
        return self

    def _send(self, req):
        self.proc.stdin.write(json.dumps(req) + '\n')
        self.proc.stdin.flush()
        line = self.proc.stdout.readline()
        if not line:
            self.proc.wait()
            raise RuntimeError(f'tax calculator worker exited unexpectedly (code {self.proc.returncode})')
        msg = json.loads(line)
        if not msg.get('ok'):
            raise RuntimeError(f'tax calculator worker failed: {msg.get("error")}')
        return msg

    def run(self, src, dst, wage_increment, row_group=None, write_manifest=False, columns=None,
            cache_store=None, cache_scale_cols=None, piece=0):
        req = {'src': src, 'dst': dst, 'wage_increment': float(wage_increment), 'row_group': row_group,
               'write_manifest': bool(write_manifest), 'columns': columns}
        if cache_store is not None:
            req['cache_store'] = cache_store
            req['cache_scale_cols'] = list(cache_scale_cols or ())
            req['piece'] = int(piece)
        return self._send(req)['manifest']

    def run_cached(self, cache_key, piece, dst, scale_factors, columns=None):
        req = {'cache_use': cache_key, 'piece': int(piece), 'dst': dst, 'wage_increment': 0.0,
               'scale_factors': {k: float(v) for k, v in scale_factors.items()}, 'columns': columns}
        return self._send(req)['manifest']

    def drop_cache(self, cache_key):
        if self.proc is not None and self.proc.poll() is None:
            self._send({'cache_drop': cache_key})

    def __exit__(self, exc_type, exc, tb):
        if self.proc is not None:
            try:
                if self.proc.stdin and not self.proc.stdin.closed:
                    self.proc.stdin.write(json.dumps({'quit': True}) + '\n')
                    self.proc.stdin.close()
                self.proc.wait(timeout=30)
            except Exception:
                self.proc.kill()
                self.proc.wait()
            self.proc = None


def _collect_pieces(folder, tag, rg_rows, run_piece, dst=None, save_io=False, src=None):
    """Runs piece-by-piece calculator requests, concatenates their outputs, and combines their manifests."""
    n_pieces = len(rg_rows)
    if n_pieces == 1:
        out_path = dst if save_io else f'{folder}/taxes_output_{tag}.piece0.parquet'
        try:
            man = run_piece(0, out_path, single=True)
            out = pd.read_parquet(out_path)
        finally:
            if not save_io and os.path.exists(out_path):
                os.remove(out_path)
        return out, man
    tables, mans = [], []
    for k in range(n_pieces):
        dst_k = f'{folder}/taxes_output_{tag}.piece{k}.parquet'
        try:
            mans.append(run_piece(k, dst_k, single=False))
            tables.append(pq.read_table(dst_k))
            assert tables[-1].num_rows == rg_rows[k], f'{dst_k}: {tables[-1].num_rows} rows for {rg_rows[k]} records'
        finally:
            if os.path.exists(dst_k):
                os.remove(dst_k)
    table = pa.concat_tables(tables)
    del tables
    if save_io:
        pq.write_table(table, dst)
    out = table.to_pandas()
    del table
    missing = {}
    for m in mans:
        for c, v in m['missing_values_in_outputs'].items():
            missing[c] = missing.get(c, 0) + v
    man = {**mans[0], 'records': int(sum(m['records'] for m in mans)), 'pieces': n_pieces,
           'missing_values_in_outputs': missing,
           'seconds': {k: round(sum(m['seconds'][k] for m in mans), 1) for k in mans[0]['seconds']}}
    if src is not None:
        man['input'] = src
    man.pop('input_sha256', None)   # the first piece's; the whole input file has no checksum of its own
    if save_io:
        with open(f'{dst}.manifest.json', 'w') as fh:
            json.dump(man, fh, indent=1)
    return out, man


def run_batch(frame, year, folder, tag, wage_increment=0.0, worker=None, save_io=True, columns=None,
              cache_store=None, cache_scale_cols=None, rg_out=None):
    """Runs the calculator's input frame (made by calculator_input.convert) through tax-simulator-gpu's batch chain
    under year's law. With a wage increment, the calculator also computes marginal tax rates on wages. When save_io is
    True, writes <folder>/taxes_input_<tag>.parquet and taxes_output_<tag>.parquet, with the output's manifest. Returns
    the output, in the input's record order, and the manifest.

    The records go through the calculator in pieces of at most settings taxes.records_per_piece records (half as large
    when wage_increment is nonzero), reusing one persistent worker process so Python, JAX and the year's law are loaded
    once. The calculator's memory grows with the number of records in a piece. The pieces (and subset runs) give the
    same output as one run: a record's taxes do not depend on the other records in its run, and the calculator's random
    draws are keyed by record id. The input parquet is written once with row groups of that size and read piece by
    piece; a settings file without records_per_piece runs every record at once."""
    path = pin()
    os.makedirs(folder, exist_ok=True)
    src = f'{folder}/taxes_input_{tag}.parquet' if save_io else f'{folder}/taxes_input_{tag}.tmp.parquet'
    dst = f'{folder}/taxes_output_{tag}.parquet'
    per_piece = int(S.get('records_per_piece') or len(frame))
    assert per_piece > 0, 'settings taxes.records_per_piece: a positive number of records'
    if wage_increment and 'records_per_piece' in S:
        per_piece = max(1, per_piece // 2)
    table_in = pa.Table.from_pandas(frame, preserve_index=False)
    pq.write_table(table_in, src, row_group_size=per_piece)
    del table_in
    pf = pq.ParquetFile(src)
    n_pieces = pf.num_row_groups
    rg_rows = [pf.metadata.row_group(k).num_rows for k in range(n_pieces)]
    del pf
    if rg_out is not None:
        rg_out[:] = rg_rows
    common.say(f'taxes: {tag} ({len(frame):,} records in {n_pieces} piece(s), wage_increment={float(wage_increment):g})')

    def _run_with(w_):
        return _collect_pieces(
            folder, tag, rg_rows,
            lambda k, out_path, single: w_.run(
                src, out_path, wage_increment, row_group=None if single else k,
                write_manifest=save_io and single, columns=columns,
                cache_store=cache_store, cache_scale_cols=cache_scale_cols, piece=k),
            dst=dst, save_io=save_io, src=src)

    try:
        if worker is not None:
            out, man = _run_with(worker)
        else:
            common.release_memory()   # before the calculator's own process takes its memory
            with _BatchWorker(path, year) as own_worker:
                out, man = _run_with(own_worker)
    finally:
        if not save_io and os.path.exists(src):
            os.remove(src)

    assert len(out) == len(frame) and out['id'].is_unique, f'{dst}: {len(out)} rows for {len(frame)} records'
    # The calculator writes the records in the input's order, with id as the first column. If an output is not in that
    # form, a merge on id puts it in the input's order.
    if not (out.columns[0] == 'id' and np.array_equal(out['id'].to_numpy(), frame['id'].to_numpy())):
        out = frame[['id']].merge(out, on='id', how='left', validate='one_to_one', indicator=True)
        gone = int((out.pop('_merge') != 'both').sum())
        assert not gone, f'{dst}: {gone} records did not come back'
    assert not man['missing_values_in_outputs'], f'{dst}: missing values {man["missing_values_in_outputs"]}'
    return out, man


def _run_cached_batch(worker, cache_key, rg_rows, ids, folder, tag, scale_factors, columns=None):
    """Re-runs a cached piece set inside the persistent worker with rescaled columns, avoiding Parquet I/O."""
    n_total = int(sum(rg_rows))
    common.say(f'taxes: {tag} ({n_total:,} records in {len(rg_rows)} piece(s), cached)')
    out, man = _collect_pieces(
        folder, tag, rg_rows,
        lambda k, out_path, single: worker.run_cached(cache_key, k, out_path, scale_factors, columns=columns))
    assert len(out) == n_total and out['id'].is_unique, f'{tag}: {len(out)} rows for {n_total} records'
    assert out.columns[0] == 'id' and np.array_equal(out['id'].to_numpy(), ids), f'{tag}: record order mismatch'
    assert not man['missing_values_in_outputs'], f'{tag}: missing values {man["missing_values_in_outputs"]}'
    return out, man


def joined_columns(out):
    """The columns in OUTPUTS, computed from a batch output, in the output's record order. The marginal rates are left
    out of a run without a wage increment, and the columns taken from the calculator's input are set later, in
    compute."""
    x = lambda c: out[c].to_numpy(float)
    cols = {}
    for name, (src, _) in OUTPUTS.items():
        if src == 'item_ded x itemizing':
            cols[name] = x('item_ded') * (x('itemizing') > 0)
        elif src == 'liab_bc - nonref - ref_iit':
            cols[name] = x('liab_bc') - x('nonref') - x('ref_iit')
        elif src in out:
            cols[name] = x(src)
        elif src.startswith('mtr_'):
            continue   # no wage increment in this run
        elif src.startswith('input '):
            continue   # set in compute, from the calculator's input
        else:
            raise KeyError(f'the calculator wrote no column {src}')
    return pd.DataFrame(cols)


# ---- The rules applied before the final run ----

SCHEDULE_A = {   # Table 2.1's category: (the file's input columns, the calculator's column of the amount claimed)
    'medical': (['med_exp'], 'claimed_medical'),
    'taxes': (['salt_inc_sales', 'salt_prop'], 'claimed_taxes'),
    'interest': (['first_mort_int'], 'claimed_interest'),
    'charity': (['char_cash', 'char_noncash'], 'claimed_charity'),
}
# Every Schedule A expense column that can make itemized deductions positive in calc_item_ded.
# A filer with none of these above zero has item_ded <= 0 < std_ded and cannot itemize or claim any category.
SCHEDULE_A_ALL_INPUTS = (
    'med_exp', 'salt_inc_sales', 'salt_prop', 'salt_pers', 'first_mort_int', 'second_mort_int', 'inv_int_exp',
    'char_cash', 'char_noncash', 'casualty_exp', 'job_exp', 'tax_prep_exp', 'other_misc_exp', 'other_item_exp',
    'auto_int_exp',
)


def apply_repealed_adjustments(df, year, w, ctx):
    """Sets to zero the adjustments to income that the law has repealed by the year (settings
    taxes.repealed_adjustments gives each item and the first tax year without it). The draw carries the PUF's 2015
    claims into every year, and the calculator ignores them under the year's law. Without this rule the file's
    adjustments and AGI would differ from the calculator's. The adjustments total and other_agi change by the dollars
    removed, and taxable Social Security is computed again on the new AGI."""
    rep = {k: int(v) for k, v in S['repealed_adjustments'].items() if not k.startswith('_')}
    gone = [k for k, y0 in rep.items() if year >= y0 and k in df]
    if not gone:
        return df
    df = df.copy(deep=False)   # the columns changed below are replaced whole; the others are shared, not copied
    filer = df['filer'].to_numpy() == 1
    assert D.FOLD['adjustments'] == -1, 'other_agi holds the adjustments with sign -1 (dollars.FOLD)'
    lines = []
    for k in gone:
        x = df[k].to_numpy(float)
        assert np.isfinite(x).all(), f'{k}: a missing value'
        lines.append(f'{k} ${(w * x)[filer].sum() / 1e9:.2f} billion on {w[filer & (x != 0)].sum() / 1e6:.2f} million filers')
        df['adjustments'] = df['adjustments'].to_numpy(float) - x
        df['other_agi'] = df['other_agi'].to_numpy(float) + x
        df[k] = 0.0
    D.retirement_items(df, in_agi=True)
    ctx['notes'].append(f'repealed adjustments set to zero under {year} law (start weights): ' + '; '.join(lines))
    return df


def apply_refund_rule(df, year, w, folder, ctx, C, worker=None):
    """The refund rule. A refund of state income tax is taxable only if the tax was deducted the year before. The rule
    sets taxable state refunds to zero on records that the calculator says do not itemize under the year's law. From
    the year in settings taxes.refund_tax_benefit_from, an itemizer's refund is also limited by the tax benefit rule.
    other_agi, which includes the refund, falls by the dollars removed, and taxable Social Security, which depends on
    AGI, is computed again. One calculator run on the records with a positive refund gives their itemizing flag and
    deductions (records with state_ref == 0 keep 0 identically). Returns the frame and puts the counts in
    ctx['refund']."""
    # 1. Run the calculator only on records with state_ref > 0; records with state_ref == 0 are unaffected.
    ref = df['state_ref'].to_numpy(float)
    assert np.isfinite(ref).all() and (ref >= 0).all(), 'state_ref: a missing or negative value'
    filer = df['filer'].to_numpy() == 1
    need = ref > 0
    need_idx = np.flatnonzero(need)
    if len(need_idx):
        inp_sub, _ = C.convert(df.iloc[need_idx])
        out_sub, _ = run_batch(inp_sub, year, folder, 'refund', wage_increment=0.0, worker=worker,
                               save_io=False, columns=['id', 'itemizing', 'claimed_taxes', 'item_ded', 'std_ded'])
        assert (inp_sub['id'].to_numpy() == df['record_id'].to_numpy()[need_idx]).all(), 'record order'
        item_sub = out_sub['itemizing'].to_numpy(float) > 0
    else:
        out_sub, item_sub = None, np.zeros(0, bool)
    row = {'returns with a refund before (millions)': w[filer & need].sum() / 1e6,
           'dollars before ($ billion)': (w * ref)[filer].sum() / 1e9,
           'records zeroed (unweighted)': int((~item_sub).sum()),
           'itemizing filers (millions)': None}
    # 2. Keep the refund on itemizers only. A refund received in year t repays year t-1's taxes. The cap on the
    #    deduction of state and local taxes therefore bears on refunds only from 2019; refunds of 2017 taxes were
    #    deducted with no cap.
    df = df.copy(deep=False)   # the columns changed below are replaced whole; the others are shared, not copied
    ref_sub = ref[need_idx]
    kept_sub = np.where(item_sub, ref_sub, 0.0)
    if int(year) >= int(S['refund_tax_benefit_from']):
        # The tax benefit rule (IRS Publication 525, worksheet 2): a refund of state income tax is taxable only to the
        # extent that deducting the tax lowered tax. An itemizer's taxable refund has two limits:
        #   (a) the taxes deduction the return claimed, less the deduction it would have claimed had it paid the refund
        #       less in tax. Under the cap, a return whose taxes paid exceed the cap by more than the refund therefore
        #       has no taxable refund;
        #   (b) the itemized deductions less the standard deduction.
        # The current year's taxes paid and deductions stand in for last year's. The cap enters through the
        # calculator's own claimed taxes, and the rule needs no parameter of the year's law.
        paid = df['salt_inc_sales'].to_numpy(float) + df['salt_prop'].to_numpy(float)
        assert np.isfinite(paid).all(), 'refund rule: a missing taxes paid, claimed taxes or deduction'
        if len(need_idx):
            paid_sub = paid[need_idx]
            claimed_sub = out_sub['claimed_taxes'].to_numpy(float)
            excess_sub = np.maximum(out_sub['item_ded'].to_numpy(float) - out_sub['std_ded'].to_numpy(float), 0.0)
            assert np.isfinite(claimed_sub).all() and np.isfinite(excess_sub).all(), \
                'refund rule: a missing taxes paid, claimed taxes or deduction'
            benefit_sub = np.maximum(claimed_sub - np.maximum(paid_sub - ref_sub, 0.0), 0.0)
            kept_sub = np.where(item_sub, np.minimum(ref_sub, np.minimum(benefit_sub, excess_sub)), 0.0)
            # Some returns report refunds that the rule would remove: SOI shows taxable refunds on about 5% of returns
            # with AGI of $2-5 million, where taxes paid are far above the cap. An itemizer therefore keeps its whole
            # refund with probability refund_reported_anyway. The random number comes from the record id and is the same
            # on every run.
            share = float(S['refund_reported_anyway'])
            if share > 0:
                rid = df['record_id'].to_numpy()[need_idx].astype(np.uint64)
                u = ((rid * np.uint64(2654435761) + np.uint64(97)) % np.uint64(2 ** 32)).astype(float) / 2 ** 32
                kept_sub = np.where(item_sub & (u < share), ref_sub, kept_sub)
        removed_benefit = np.zeros(len(df), float)
        removed_benefit[need_idx] = np.where(item_sub, ref_sub, 0.0) - kept_sub
        row.update({'itemizer refunds cut by the tax benefit rule (unweighted)': int((item_sub & (kept_sub < ref_sub - 1e-6)).sum()),
                    'itemizer refund dollars removed by the tax benefit rule, filers ($ billion)':
                        (w * removed_benefit)[filer].sum() / 1e9})
    kept = np.zeros(len(df), float)
    kept[need_idx] = kept_sub
    # 3. Lower other_agi, which includes the refund with sign +1 (dollars.FOLD), by the dollars the rule removed.
    df['state_ref'] = kept
    ref2 = df['state_ref'].to_numpy(float)
    assert (ref2 <= ref + 1e-9).all(), 'the refund rule only removes refunds'
    assert D.FOLD['state_ref'] == 1, 'other_agi is built from state_ref with sign +1 (dollars.FOLD)'
    df['other_agi'] = df['other_agi'].to_numpy(float) + D.FOLD['state_ref'] * (ref2 - ref)
    # 4. Compute taxable Social Security again on the lower AGI by the section 86 worksheet
    #    (dollars.retirement_items takes the old amount out of other_agi first).
    ss_before = df['ss_taxable'].to_numpy(float).copy()
    D.retirement_items(df, in_agi=True)
    ss_after = df['ss_taxable'].to_numpy(float)
    row.update({'records whose taxable Social Security fell with the refund (unweighted)': int((ss_after < ss_before - 1e-6).sum()),
                'taxable Social Security removed with the refund, filers ($ billion)': (w * (ss_before - ss_after))[filer].sum() / 1e9})
    row.update({'returns with a refund after (millions)': w[filer & (ref2 > 0)].sum() / 1e6,
                'dollars after ($ billion)': (w * ref2)[filer].sum() / 1e9,
                'non-filer dollars before ($ billion)': (w * ref)[~filer].sum() / 1e9})
    ctx['refund'] = row
    ctx['notes'].append(
        f"refund rule: taxable state refunds zeroed on records that do not itemize: filer returns with "
        f"a refund {row['returns with a refund before (millions)']:.2f} million -> "
        f"{row['returns with a refund after (millions)']:.2f} million, dollars ${row['dollars before ($ billion)']:.1f} "
        f"billion -> ${row['dollars after ($ billion)']:.1f} billion (start weights)")
    return df, (need_idx, item_sub)


def table21_averages(year):
    """SOI Table 2.1's amount and number of claiming returns for each Schedule A category, over all AGI groups, as
    (amount, count). None for a year without the table."""
    t = pd.read_csv(os.path.join(common.PIPELINE, S['greedy_schedule_a']['table21']))
    # Taxes paid is Table 2.1's state and local line (category taxes_state_local), as in the targets.
    t = t.assign(category=t.category.replace({'taxes_state_local': 'taxes'}))[t.category != 'taxes']
    t = t[(t.year == year) & t.category.isin(list(SCHEDULE_A))]   # the residual category has an amount only
    if not len(t):
        return None
    assert t[['count', 'amount']].notna().all().all(), f'Table 2.1 {year}: a missing count or amount'
    return {c: (float(g['amount'].sum()), float(g['count'].sum())) for c, g in t.groupby('category') if c in SCHEDULE_A}


def prior_factor(col, year):
    """The growth of a PUF amount from the PUF's year to the target year declared in growth.yaml, for the report, and
    its series. NaN, with the reason, where the series cannot be read."""
    from shared import growth as GR
    try:
        spec = GR.line(col, year)['source']
        t, s0 = year, common.PUF_YEAR
        f = GR._factor(spec, t) / GR._factor(spec, s0) if spec['series'] == 'soi 1.4' else GR.level(spec, t) / GR.level(spec, s0)
        return float(f), GR.describe(col, year)
    except Exception as e:   # reported in the table, not hidden
        return float('nan'), f'not read: {type(e).__name__}: {str(e)[:80]}'


def greedy_schedule_a(df, year, w, folder, ctx, C, worker=None, refund_item=None):
    """The greedy Schedule A step. Multiplies each Schedule A category's inputs by one factor s, chosen to bring the
    start's dollars per claiming return close to Table 2.1's. Each pass runs the calculator with the current factors on
    the filing records that have any positive Schedule A input (non-filers and filers with none cannot itemize or claim
    any category) and sets each category's next factor to s times Table 2.1's average over the start's. The factor is
    held between 1 - max_move and 1 + max_move. Returns the frame with the inputs multiplied (unchanged when the year
    has no Table 2.1) and whether it filled the pre-refund itemizing filer count."""
    G = S['greedy_schedule_a']
    target = table21_averages(year)
    if target is None:
        ctx['notes'].append(f'greedy Schedule A step: no Table 2.1 for {year}; the declared priors stand')
        return df, False
    assert set(target) == set(SCHEDULE_A), f'Table 2.1 {year} categories {sorted(target)}'
    filer = df['filer'].to_numpy() == 1
    # The Schedule A inputs before any factor. Check presence and finiteness on all rows once.
    base = {}
    for cols, _ in SCHEDULE_A.values():
        for col in cols:
            assert col in df and np.isfinite(df[col].to_numpy(float)).all(), f'{col}: missing from the file or missing values'
            base[col] = df[col].to_numpy(float).copy()
    has_sched_a = np.zeros(len(df), bool)
    for col in SCHEDULE_A_ALL_INPUTS:
        if col in df:
            has_sched_a |= df[col].to_numpy(float) > 0
    active = filer & has_sched_a
    active_idx = np.flatnonzero(active)
    w_sub = w[active_idx]
    # Convert the active subset once; none of calculator_input.convert's other columns depend on the 6 scaled inputs.
    assert worker is not None, 'greedy_schedule_a requires a persistent calculator worker'
    inp_sub, _ = C.convert(df.iloc[active_idx])
    assert (inp_sub['id'].to_numpy() == df['record_id'].to_numpy()[active_idx]).all(), 'record order'
    s = {c: 1.0 for c in SCHEDULE_A}
    lo, hi = 1.0 - G['max_move'], 1.0 + G['max_move']
    rows = []
    # 1. The passes (settings greedy_schedule_a.passes). Pass 1 caches the prepared subset in the worker; later passes
    #    rescale only the 6 Schedule A columns in memory without writing the whole input table to disk again.
    scale_cols = [col for cols, _ in SCHEDULE_A.values() for col in cols]
    ids_sub = inp_sub['id'].to_numpy()
    rg_rows = []
    try:
        for p in range(int(G['passes'])):
            cols_out = ['id', 'claimed_medical', 'claimed_taxes', 'claimed_interest', 'claimed_charity']
            if p == 0 and refund_item is not None:
                cols_out = cols_out + ['itemizing']
            if p == 0:
                out, man = run_batch(inp_sub, year, folder, f'greedy{p + 1}', wage_increment=0.0, worker=worker,
                                     save_io=False, columns=cols_out, cache_store='greedy',
                                     cache_scale_cols=scale_cols, rg_out=rg_rows)
                del inp_sub
            else:
                scale_factors = {col: s[c] for c, (cols, _) in SCHEDULE_A.items() for col in cols}
                out, man = _run_cached_batch(worker, 'greedy', rg_rows, ids_sub, folder, f'greedy{p + 1}',
                                             scale_factors, columns=cols_out)
            if p == 0 and refund_item is not None:
                # Pass 1 runs unscaled (s = 1) on every filer that can itemize; combine with the refund-pass itemizing
                # flags on state_ref > 0 records to get the exact pre-refund count of itemizing filers.
                need_idx, item_sub = refund_item
                item_before = np.zeros(len(df), bool)
                item_before[active_idx] = out['itemizing'].to_numpy(float) > 0
                item_before[need_idx] = item_sub
                ctx['refund']['itemizing filers (millions)'] = w[filer & item_before].sum() / 1e6
            for c, (cols, claimed) in SCHEDULE_A.items():
                x = out[claimed].to_numpy(float)
                claim = x > 0
                avg = float((w_sub * x)[claim].sum() / w_sub[claim].sum())
                soi_avg = target[c][0] / target[c][1]
                new = float(np.clip(s[c] * soi_avg / avg, lo, hi))
                rows.append({'pass': p + 1, 'category': c, 'factor used (s)': s[c], 'start $ per claiming return': avg,
                             'Table 2.1 $ per claiming return': soi_avg, 'claiming returns, start (millions)': w_sub[claim].sum() / 1e6,
                             'Table 2.1 returns (millions)': target[c][1] / 1e6, 'next factor': new,
                             'held at the limit': bool(new in (lo, hi))})
                s[c] = new
    finally:
        worker.drop_cache('greedy')
    # 2. Report each category's factor against the growth declared for it, and multiply the inputs by the factors.
    tab = pd.DataFrame(rows)
    pri = []
    for c, (cols, _) in SCHEDULE_A.items():
        f, src = prior_factor(cols[0], year)
        pri.append({'category': c, 'input columns': ', '.join(cols), 'declared growth from the PUF year (prior)': f,
                    'prior series': src, 'multiplier s on the prior': s[c],
                    'factor used, prior x s': f * s[c] if np.isfinite(f) else float('nan')})
    pri = pd.DataFrame(pri)
    tab.to_csv(f'{folder}/schedule_a_passes.csv', index=False)
    pri.to_csv(f'{folder}/schedule_a_factors.csv', index=False)
    ctx['greedy'] = pri
    ctx['greedy_passes'] = tab
    ctx['notes'].append('greedy Schedule A step: multipliers on the priors ' +
                        ', '.join(f'{c} {v:.3f}' for c, v in s.items()))
    out_df = df.copy(deep=False)
    for c, (cols, _) in SCHEDULE_A.items():
        for col in cols:
            out_df[col] = base[col] * s[c]
    return out_df, refund_item is not None


# ---- Computing the taxes ----

def compute(df, year, w, folder):
    """Computes every record's taxes and joins them to the file. df is the start, after the non-microdata imputations,
    and w is the start's weights. Returns the frame with the columns in OUTPUTS, and a dict of notes for the
    summary."""
    from shared import calculator_input as C
    ctx = {'notes': [], 'runs': {}}
    # 1. Drop the computed columns that a start from an earlier year's file carries. They were computed under that
    #    year's law and dollars.
    stale = [c for c in OUTPUTS if c in df]
    if stale:
        df = df.drop(columns=stale)
        ctx['notes'].append(f'the start\'s computed columns (from its own year) dropped and computed again under '
                            f'{int(year)} law: {len(stale)} columns')
    # 2. Apply the three rules and the final calculator run, reusing one persistent calculator worker throughout.
    df = apply_repealed_adjustments(df, int(year), w, ctx)
    common.release_memory()   # before the calculator worker takes its memory
    with _BatchWorker(pin(), year) as worker:
        df, refund_item = apply_refund_rule(df, year, w, folder, ctx, C, worker=worker)
        df, refund_item_filled = greedy_schedule_a(df, year, w, folder, ctx, C, worker=worker, refund_item=refund_item)
        # 3. The final calculator run, with marginal tax rates on wages.
        inp, notes = C.convert(df)
        ctx['conversion'] = notes
        out, man = run_batch(inp, year, folder, 'final', wage_increment=float(S['wage_increment']), worker=worker)
    ctx['runs']['final'] = man
    cols = joined_columns(out)
    assert (inp['id'].to_numpy() == df['record_id'].to_numpy()).all(), 'record order'
    # 4. Replace the drawn deductible half of self-employment tax with the calculator's, which it computes from each
    #    person's self-employment income and wages; the calculator never reads the drawn deduction. The adjustments
    #    total and other_agi change with it, and taxable Social Security is computed again. The file's AGI then equals
    #    the calculator's.
    new_se = out['liab_seca_er'].to_numpy(float)
    assert np.isfinite(new_se).all() and (new_se >= 0).all(), 'liab_seca_er: a missing or negative value'
    old_se = df['se_tax_ded'].to_numpy(float)
    filer_ = df['filer'].to_numpy() == 1
    ctx['notes'].append(f'deductible half of self-employment tax from the calculator (start weights): drawn '
                        f'${(w * old_se)[filer_].sum() / 1e9:.2f} billion, calculator\'s ${(w * new_se)[filer_].sum() / 1e9:.2f} '
                        f'billion on filers; {int((np.abs(new_se - old_se) > 1).sum()):,} records changed')
    df = df.copy(deep=False)   # the columns changed and added below are set whole; the others are shared, not copied
    df['se_tax_ded'] = new_se
    df['adjustments'] = df['adjustments'].to_numpy(float) + (new_se - old_se)
    df['other_agi'] = df['other_agi'].to_numpy(float) - (new_se - old_se)
    D.retirement_items(df, in_agi=True)
    # 5. Join the computed columns to the file, with the charity columns taken from the calculator's input.
    item = out['itemizing'].to_numpy(float) > 0
    if not refund_item_filled:
        # No Table 2.1 greedy step ran, so rows with state_ref == 0 had identical calculator inputs in final and before
        # the refund rule; combine with the refund-pass flags on state_ref > 0 rows for the exact pre-refund count.
        need_idx, item_sub = refund_item
        item_before = item.copy()
        item_before[need_idx] = item_sub
        ctx['refund']['itemizing filers (millions)'] = w[filer_ & item_before].sum() / 1e6
    for name, (src, _) in OUTPUTS.items():
        if src.startswith('input '):
            col = src.split(' ')[1]
            cols[name] = inp[col].to_numpy(float) * item
    assert not [c for c in cols if c in df], 'a computed column already in the file'
    for c in cols:
        df[c] = cols[c].to_numpy()
    bad = [c for c in cols if not np.isfinite(df[c].to_numpy(float)).all()]
    assert not bad, f'computed columns with missing or infinite values: {bad}'
    with open(f'{folder}/conversion_notes.txt', 'w') as fh:
        fh.write('\n'.join(notes) + '\n')
    ctx['notes'].append(f'taxes computed under {int(year)} law by tax-simulator-gpu {S["commit"][:12]} '
                        f'({", ".join(man["devices"])}, {man["seconds"]["frame steps and taxes"]} s); columns joined: '
                        + ', '.join(cols.columns))
    return df, ctx


def summary_lines(ctx, df, w0, w1):
    """The taxes section of the reweighting's summary.md, also written to taxes/taxes_summary.md: the notes, each main
    computed column's returns and dollars before and after the reweighting, the refund rule's counts and the Schedule A
    factors."""
    filer = df['filer'].to_numpy() == 1
    lines = ['## Taxes computed inside the model (taxes.py)', ''] + [f'- {n}' for n in ctx['notes']] + ['']
    tab = []
    for c in ['calc_agi', 'calc_item_ded_claimed', 'calc_qbi_ded', 'calc_txbl_inc', 'calc_liab_bc', 'calc_liab_amt',
              'calc_ctc_nonref', 'calc_ctc_ref', 'calc_eitc', 'calc_liab_after_credits', 'calc_liab_iit',
              'calc_liab_seca', 'calc_liab_pr']:
        x = df[c].to_numpy(float)
        tab.append({'column': c, 'returns with any, before (millions)': w0[filer & (x != 0)].sum() / 1e6,
                    'after (millions)': w1[filer & (x != 0)].sum() / 1e6,
                    'filers, before ($ billion)': (w0 * x)[filer].sum() / 1e9,
                    'after ($ billion)': (w1 * x)[filer].sum() / 1e9,
                    'non-filers, after ($ billion)': (w1 * x)[~filer].sum() / 1e9})
    lines += [pd.DataFrame(tab).to_markdown(index=False, floatfmt=',.2f'), '']
    if 'refund' in ctx:
        lines += ['Taxable state refunds after the rule, start weights:', '',
                  pd.Series(ctx['refund']).to_frame('').to_markdown(floatfmt=',.3f'), '']
    if 'greedy' in ctx:
        lines += ['Schedule A factors, each against its declared prior:', '',
                  ctx['greedy'].to_markdown(index=False, floatfmt=',.4f'), '',
                  'The passes (dollars per claiming return, start against Table 2.1):', '',
                  ctx['greedy_passes'].to_markdown(index=False, floatfmt=',.4f'), '']
    return lines


# ---- The calculator targets on a finished file ----

def evaluate(df, rows, w0, w1):
    """The targets on the calculator's columns, evaluated on the file under the weights w0 and w1, with the columns of
    solver.fit_table. A year with no calculator targets gets an empty table."""
    from reweight import solver as SV
    from reweight import target_list as TLS
    if not len(rows):   # a year with no calculator entries
        return pd.DataFrame(columns=['group', 'target', 'value', 'kind', 'before', 'after', 'se', 'miss_in_se'])
    F, T, averages = TLS.conditions(df, rows, w0)
    se, identity = rows['se'].to_numpy(float), rows['identity'].to_numpy(bool)
    return SV.fit_table(w0, w1, F, T, se, averages, rows, identity)
