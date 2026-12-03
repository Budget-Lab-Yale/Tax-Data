"""The report on one year's reweighting: a short page (report.md) and a full table behind each of its sections, in the
year's tilt folder. Reads file_<year>.parquet, fit.csv and targets.csv.

The sections: 1. every target and how far the reweighted file misses it; 2. thin cells, the targets that rest on few
records; 3. SOI's published numbers that are not targets, against the file; 4. what the reweighting moved in a set of
standard statistics (holders and totals of every dollar item, by AGI group, age and filing); 5. how much the trained
networks disagree on those statistics; 6. the checks of the non-microdata imputations. A number the run did not write
is reported as missing, never filled in. The page lists a statistic only if MIN_RECORDS records hold the item. Moves
are ranked against the cell's gross, the total of the item's absolute values. The reason: for an item that can be
negative, a total near zero would make a small move look large. FEATURES.md, "6. Output", lists the files.
"""
import datetime
import os
import re
import subprocess

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

from shared import common
from shared import dollars as D
from reweight import solver as SV
from prep import soi as TG

TOP = 8                 # rows of each table shown on the page
MIN_RECORDS = 200       # records holding the item, for a statistic to be listed on the page
# The solver's thin-cell thresholds (effective records, weight factor), as the page states them.
THIN = {'warning': SV.THIN_WARNING, 'stop': SV.THIN_STOP}
SOI_CV = f'{common.TARGETS}/soi_cv/soi_cv.csv'   # written by prep/soi_cv.py
AGI_GROUPS = [(-np.inf, 1, 'AGI below $1'), (1, 25e3, 'AGI $1-25k'), (25e3, 50e3, 'AGI $25k-50k'),
              (50e3, 100e3, 'AGI $50k-100k'), (100e3, 200e3, 'AGI $100k-200k'), (200e3, 1e6, 'AGI $200k-1m'),
              (1e6, np.inf, 'AGI $1m and over')]

# ---- Plain names ----

LABELS = {
    'agi': 'adjusted gross income', 'wages': 'salaries and wages', 'wages1': "primary filer's wages",
    'wages2': "spouse's wages", 'txbl_int': 'taxable interest', 'exempt_int': 'tax-exempt interest',
    'dividends': 'ordinary dividends', 'capital_gains': 'Schedule D net capital gain or loss',
    'capital_gains_line13': 'capital gain or loss with distributions (Form 1040 line 13)',
    'kg_st': 'short-term capital gain or loss, before the $3,000 loss limit',
    'kg_lt': 'long-term capital gain or loss, before the $3,000 loss limit',
    'kg_dist': 'capital gain distributions on Form 1040',
    'other_agi': 'all other income in AGI', 'business_income': 'business income (Schedules C, E and F)',
    'sch_cf_income': 'Schedule C and F net income', 'sch_e_income': 'Schedule E net income',
    'gross_pens_dist': 'pensions and annuities, total (taxable plus the rest, computed)',
    'nontxbl_pens_dist': 'pensions and annuities, the non-taxable rest', 'gross_ss': 'Social Security benefits, total',
    'ss_taxable': 'Social Security benefits, taxable (section 86 worksheet, computed)',
    'txbl_pens_dist': 'pensions and annuities, taxable',
    'txbl_ira_dist': 'taxable IRA distributions', 'other_gains': 'sales of property other than capital assets',
    'ui': 'unemployment compensation', 'alimony': 'alimony received',
    'state_ref': 'state income tax refunds', 'adjustments': 'statutory adjustments',
    'sole_prop': 'business or profession (Schedule C)', 'farm': 'farm (Schedule F)',
    'part_passive': 'partnership passive income', 'part_active': 'partnership nonpassive income',
    'part_passive_loss': 'partnership passive loss', 'part_active_loss': 'partnership nonpassive loss',
    'part_179': 'partnership section 179 deduction', 'scorp_passive': 'S corporation passive income',
    'scorp_active': 'S corporation nonpassive income', 'scorp_passive_loss': 'S corporation passive loss',
    'scorp_active_loss': 'S corporation nonpassive loss', 'scorp_179': 'S corporation section 179 deduction',
    'rent': 'rent and royalty income', 'rent_loss': 'rent and royalty loss', 'estate': 'estate and trust income',
    'estate_loss': 'estate and trust loss', 'farm_rent': 'farm rental income', 'sche_other': 'other Schedule E items',
    'se1': "primary filer's self-employment income", 'se2': "spouse's self-employment income",
    'first_mort_int': 'home mortgage interest deduction', 'salt_prop': 'real estate tax deduction',
    'care_exp': 'child care expenses', 'net_worth': 'net worth', 'total_consumption': 'total consumption',
    'value.cash': 'cash and transaction accounts', 'value.equities': 'stocks and stock funds', 'value.bonds': 'bonds and bond funds',
    'value.dc': 'IRAs and defined-contribution accounts', 'value.db': 'defined-benefit pensions',
    'value.life_ins': 'cash value of life insurance', 'value.annuities': 'annuities', 'value.trusts': 'trusts and managed accounts',
    'value.other_fin': 'other financial assets', 'value.pass_throughs': 'privately held businesses',
    'value.primary_home': 'primary home', 'value.other_home': 'other residential real estate',
    'value.re_fund': 'nonresidential real estate', 'value.other_nonfin': 'vehicles and other nonfinancial assets',
    'value.primary_mortgage': 'mortgage on the primary home', 'value.other_mortgage': 'other residential debt',
    'value.credit_lines': 'other lines of credit', 'value.credit_cards': 'credit card balances',
    'value.installment_debt': 'installment debt', 'value.other_debt': 'other debt',
    'w_kg_primary_home': 'unrealized gain on the primary home', 'w_kg_other_re': 'unrealized gain on other real estate',
    'w_kg_pass_throughs': 'unrealized gain on businesses', 'w_kg_other': 'unrealized gain on stocks and funds',
    'c_clothing': 'clothing and footwear', 'c_motor_vehicles': 'motor vehicles and parts',
    'c_durables': 'other durable goods', 'c_other_nondurables': 'other nondurable goods',
    'c_food_off_premises': 'food and beverages at home', 'c_gasoline': 'gasoline and other energy goods',
    'c_housing_utilities': 'housing and utilities', 'c_other_services_health': 'health care and other services'}
IRS_ITEM_LABELS = {'wages': 'salaries and wages', 'txbl_int': 'taxable interest', 'dividends': 'ordinary dividends',
                   'capital_gains': 'Schedule D net gain less net loss'}
FAMILY_LABELS = {f: v['soi'] for f, v in TG.FAMILIES.items()}
AGE_PLAIN = dict(zip(common.AGE_LABELS, ['primary filer under 26', 'primary filer 26-34', 'primary filer 35-44',
                                         'primary filer 45-54', 'primary filer 55-64', 'primary filer 65 and over',
                                         'dependent filer under 18', 'dependent filer 18-25',
                                         'dependent filer 26 and over']))


def label(v):
    """A variable's plain name."""
    return LABELS.get(v, v.replace('_', ' '))


def describe(kind, group, target):
    """A target's plain name and its cell, from its key."""
    cell = group
    words = target.split(' ')
    if kind == 'IRS':
        what = {'returns': 'number of returns', 'joint returns': 'joint returns'}.get(target)
        if what is None:
            item, stat = target.rsplit(' ', 1)
            what = f"{IRS_ITEM_LABELS.get(item, label(item))}, {'number of returns' if stat == 'count' else 'amount'}"
            if item == 'capital_gains' and stat == 'count':
                what = 'returns with a Schedule D net gain or a net loss'
        cell = 'all returns' if group == 'all' else f'AGI {group}'
    elif kind == 'business' and len(words) == 3 and words[0] in FAMILY_LABELS:
        fam, side, stat = words
        what = f"{FAMILY_LABELS[fam]}, {side.replace('_', ' ')}, {'number of returns' if stat == 'count' else 'amount'}"
        cell = f'AGI {group}'
    elif kind == 'consumption' and target.endswith(', average'):
        what = f'{label(target[:-len(", average")])}, average per unit'
        cell = re.sub(r'^CEX \d{4}, ', '', group)
        cell = 'all units' if cell == 'all' else cell
    elif kind == 'wealth':
        what = 'share of units' if target == 'share of units' else 'net worth'
        cell = 'all units' if group == 'all' else f'net worth {group}'
    elif kind == 'non-filer people':
        what = 'people'
        cell = re.sub(r'aged (\d+)_(\d+)', r'aged \1-\2', group).replace('aged 75p', 'aged 75 and over')
    elif kind == 'non-filers':
        what, cell = 'non-filer units', 'all'
    elif kind in ('age', 'age by AGI', 'age by status', 'status by AGI'):
        what = 'number of returns'
        cell = group.replace('non-joint', 'returns other than joint').replace('joint,', 'joint returns,') \
            .replace('primary', 'primary filer aged')
    else:
        what = target
    return what, cell


def show(v, stat):
    """A number as the page prints it."""
    if v is None or not np.isfinite(v):
        return '' if v is None or np.isnan(v) else ('inf' if v > 0 else '-inf')
    if stat in ('share', 'worker share'):
        return f'{100 * v:.2f}%'
    if stat in ('amount', 'average', 'total'):
        a = abs(v)
        return f'${v / 1e9:,.1f} billion' if a >= 1e9 else f'${v / 1e6:,.1f} million' if a >= 1e6 else f'${v:,.0f}'
    return f'{v / 1e6:,.2f} million' if abs(v) >= 1e6 else f'{v:,.0f}'


def table(df, floatfmt=',.2f'):
    """A data frame as a markdown table, or '(none)'."""
    return df.to_markdown(index=False, floatfmt=floatfmt) if len(df) else '(none)'


# ---- Reading the run ----

DOLLAR_SKIP = set(D.RATIOS) | set(D.AGE_SLOTS) | {'weeks_primary', 'weeks_spouse', 'hours_primary', 'hours_spouse',
                                                  'business_income_drawn', 'other_agi_remainder'} | \
    {v for v in D.ORDER if v.startswith('biz_workers_')}      # the QBI items' outside workers: counts, not dollars
DOLLAR_EXTRA = ['agi', 'capital_gains_line13', 'sch_cf_income', 'sch_e_income', 'wages1', 'wages2', 'se1', 'se2',
                'value.primary_mortgage', 'total_consumption', 'net_worth']


def _needed_columns(available):
    """The subset of columns in file_<year>.parquet that report_tilt.py actually reads."""
    avail = set(available)
    base = ['weight_start', 'weight', 'filer', 'age_range', 'filing_status', 'model', 'gross_pens_dist', *D.AGI_PARTS]
    fam = [c for f in TG.FAMILIES.values() for c in f['income'] + f['loss']]
    dollars = [v for v in dict.fromkeys(D.ORDER + DOLLAR_EXTRA) if v not in DOLLAR_SKIP]
    return [c for c in dict.fromkeys(base + fam + dollars) if c in avail]


def read_run(run, year):
    """The year's file (with AGI added), the solver's fit table and the target list."""
    path = f'{run}/file_{year}.parquet'
    cols = _needed_columns(pq.read_schema(path).names)
    df = pd.read_parquet(path, columns=cols)
    fit = pd.read_csv(f'{run}/fit.csv')
    tl = pd.read_csv(f'{run}/targets.csv')
    for c in ('weight_start', 'weight'):
        assert c in df, f'file_{year}.parquet has no {c} column'
        w = df[c].to_numpy(float)
        assert np.isfinite(w).all() and (w >= 0).all(), f'{c}: {(~np.isfinite(w)).sum()} records not finite or negative'
    # A start from an earlier year's file carries the records that year gave no weight. They stay at zero, have no
    # weight factor and add nothing to a weighted figure, so the report leaves them out.
    none = df['weight_start'].to_numpy(float) == 0
    if none.any():
        print(f'report: {int(none.sum()):,} of {len(df):,} records have no starting weight (zero in the previous year\'s file); left out of the report')
        assert (df.loc[none, 'weight'] == 0).all(), 'a record with no starting weight has a weight after the tilt'
        df = df.loc[~none].reset_index(drop=True)
    df['agi'] = D.agi(df)
    return df, fit, tl


def as_bool(s):
    """A column of true and false values as read from a CSV file, as booleans."""
    return s.astype(str).str.strip().str.lower().isin(['true', '1', '1.0'])


# ---- Section 1: every target ----

def target_table(fit, tl, notes):
    """Every target: the solver's fit table joined to the target list's other columns."""
    t = fit.copy()
    key = ['kind', 'group', 'target']
    extra = [c for c in tl.columns if c not in key and c not in t.columns]
    t = t.merge(tl[key + extra], on=key, how='left', validate='one_to_one', indicator=True)
    missing = int((t.pop('_merge') == 'left_only').sum())
    if missing:
        notes.append(f'{missing} targets in fit.csv are not in targets.csv.')
    if t['se'].isna().any():
        notes.append(f"{t['se'].isna().sum()} targets have no standard error (shown blank).")
    t['miss'] = t['after'] - t['value']
    t['miss (%)'] = 100 * (t['after'] / t['value'] - 1)
    t['over_1_se'] = as_bool(t['over_1_se'])
    plain = [describe(k, g, x) for k, g, x in zip(t['kind'], t['group'], t['target'])]
    t['what'], t['cell'] = [p[0] for p in plain], [p[1] for p in plain]
    t['fit_row'] = np.arange(len(t))   # the row's place in fit.csv, the order the conditions come in
    t = t.assign(_z=t['miss_in_se'].abs(), _p=t['miss (%)'].abs())
    t = t.sort_values(['over_1_se', '_z', '_p', 'fit_row'], ascending=[False, False, False, True], na_position='last')
    first = ['kind', 'group', 'target', 'what', 'cell', 'statistic', 'value', 'se', 'before', 'after', 'miss',
             'miss (%)', 'miss_in_se', 'over_1_se']
    return t[first + [c for c in t.columns if c not in first and not c.startswith('_')]]


def target_page(t, notes):
    """Section 1 of the page: misses by kind of target, and the largest misses."""
    by = t.groupby('kind', sort=False).agg(targets=('value', 'size'), over_1_se=('over_1_se', 'sum'),
                                           largest_miss_pct=('miss (%)', lambda s: s.abs().max()),
                                           largest_miss_se=('miss_in_se', lambda s: s.abs().max()))
    by = by.reset_index().rename(columns={'kind': 'kind of target', 'over_1_se': 'miss over 1 se',
                                          'largest_miss_pct': 'largest miss (%)',
                                          'largest_miss_se': 'largest miss (standard errors)'})
    gave = t[t['over_1_se']].head(TOP)
    shown = pd.DataFrame({'target': gave['what'], 'cell': gave['cell'],
                          'value': [show(v, s) for v, s in zip(gave['value'], gave['statistic'])],
                          'standard error': [show(v, s) for v, s in zip(gave['se'], gave['statistic'])],
                          'file': [show(v, s) for v, s in zip(gave['after'], gave['statistic'])],
                          'miss (%)': gave['miss (%)'].round(2), 'miss (standard errors)': gave['miss_in_se'].round(2)})
    out = [f"{len(t)} targets; {int(t['over_1_se'].sum())} are more than one standard error from their value (an identity: missed at all).", '', table(by, ',.3g'), '']
    if len(gave):
        out += [f'The {len(gave)} with the largest misses:', '', table(shown), '']
    return out + [f'- {n}' for n in notes] + ['', 'Full table: report_targets.csv.']


# ---- Section 2: thin cells ----

def thin_cells(t):
    """Section 2: the solver's thin-cell measures, stops first, then warnings, each thinnest first."""
    th = t.copy()
    th['flag'] = th['flag'].fillna('').astype(str)
    th['why'] = ''      # left blank; the solver's flag_reason names the test behind a flag
    rank = th['flag'].map({'stop': 0, 'warning': 1}).fillna(2)
    th = th.assign(_r=rank).sort_values(['_r', 'effective_records'])
    return th[['kind', 'group', 'target', 'what', 'cell', 'records', 'effective_records', 'largest_weight_factor',
               'flag', 'why']]


def thin_page(th):
    """Section 2 of the page: the count of stops and warnings, and the thinnest cells."""
    n = th['flag'].value_counts()
    out = [f"{n.get('stop', 0)} stops and {n.get('warning', 0)} warnings among {len(th)} targets "
           f"(warning: fewer than {THIN['warning'][0]} effective records or a weight factor above "
           f"{THIN['warning'][1]}; stop: fewer than {THIN['stop'][0]} or above {THIN['stop'][1]}).", '']
    if len(th):
        s = th.head(TOP)
        out += ['The thinnest cells:', '', table(pd.DataFrame({
            'target': s['what'], 'cell': s['cell'],
            'records': [('' if pd.isna(v) else f'{v:,.0f}') for v in s['records']],
            'effective records': s['effective_records'].round(1),
            'largest weight factor': s['largest_weight_factor'].round(2), 'flag': s['flag'],
            'tripped by': s['why']}), ',.1f'), '']
    return out + ['Full table: report_thin_cells.csv.']


# ---- Section 3: published numbers ----

def family_net(df, fam):
    """A business family's net income on each record: its income items less its loss items (prep/soi.py FAMILIES)."""
    f = TG.FAMILIES[fam]
    return df[f['income']].to_numpy(float).sum(1) - (df[f['loss']].to_numpy(float).sum(1) if f['loss'] else 0.0)


pos = lambda x: np.where(x > 0, x, 0.0)    # the positive part
neg = lambda x: np.where(x < 0, -x, 0.0)   # the negative part, as a positive amount
# The published lines compared, from Tables 1.4 and 1.7: (SOI's line, as a pattern on the item names of the SOI
# mirror (our copy of SOI's tables), without ' > number of returns' or ' > amount'; the record's amount for it, positive
# where SOI's is; the statistics compared; a note).
LINES = [
    ('number of returns', lambda d: np.ones(len(d)), ['count'], ''),
    ('adjusted gross income less deficit', lambda d: d['agi'].to_numpy(float), ['amount'], ''),
    ('salaries and wages', lambda d: d['wages'].to_numpy(float), ['count', 'amount'], ''),
    ('taxable interest', lambda d: d['txbl_int'].to_numpy(float), ['count', 'amount'], ''),
    ('tax exempt interest', lambda d: d['exempt_int'].to_numpy(float), ['count', 'amount'], ''),
    ('ordinary dividends', lambda d: d['dividends'].to_numpy(float), ['count', 'amount'], ''),
    ('state income tax refunds', lambda d: d['state_ref'].to_numpy(float), ['count', 'amount'], ''),
    ('alimony received', lambda d: d['alimony'].to_numpy(float), ['count', 'amount'], ''),
    ('business or profession > net income', lambda d: pos(family_net(d, 'sole_prop')), ['count', 'amount'], ''),
    ('business or profession > net loss', lambda d: neg(family_net(d, 'sole_prop')), ['count', 'amount'], ''),
    ('capital gain distributions( reported on form 1040)?', lambda d: d['kg_dist'].to_numpy(float), ['count', 'amount'],
     'distributions reported directly on Form 1040, without Schedule D'),
    ('sales of capital assets( reported on form 1040, schedule d)? > taxable net gain',
     lambda d: pos(d['capital_gains'].to_numpy(float)), ['count', 'amount'],
     'the targets fix returns with a gain or a loss, and gains less losses, not each'),
    ('sales of capital assets( reported on form 1040, schedule d)? > taxable net loss',
     lambda d: neg(d['capital_gains'].to_numpy(float)), ['count', 'amount'],
     'the targets fix returns with a gain or a loss, and gains less losses, not each'),
    ('sales of property other than capital assets > net gain', lambda d: pos(d['other_gains'].to_numpy(float)),
     ['count', 'amount'], ''),
    ('sales of property other than capital assets > net loss', lambda d: neg(d['other_gains'].to_numpy(float)),
     ['count', 'amount'], ''),
    (r'(taxable ira distributions|taxable individual retirement arrangement \(ira\) distributions)',
     lambda d: d['txbl_ira_dist'].to_numpy(float), ['count', 'amount'], ''),
    ('pensions and annuities > total', lambda d: d['gross_pens_dist'].to_numpy(float),
     ['count', 'amount'], 'taxable pensions plus the drawn non-taxable rest'),
    ('pensions and annuities > taxable', lambda d: d['txbl_pens_dist'].to_numpy(float), ['count', 'amount'], ''),
    ('total rental and royalty > net income', lambda d: pos(family_net(d, 'rent_royalty')), ['count', 'amount'], ''),
    (r'total rental and royalty > net loss.*', lambda d: neg(family_net(d, 'rent_royalty')), ['count', 'amount'], ''),
    ('partnership and s corporation > net income', lambda d: pos(family_net(d, 'pship_scorp')), ['count', 'amount'], ''),
    ('partnership and s corporation > net loss', lambda d: neg(family_net(d, 'pship_scorp')), ['count', 'amount'], ''),
    ('estate and trust > net income', lambda d: pos(family_net(d, 'estate_trust')), ['count', 'amount'], ''),
    ('estate and trust > net loss', lambda d: neg(family_net(d, 'estate_trust')), ['count', 'amount'], ''),
    ('farm > net income', lambda d: pos(family_net(d, 'farm')), ['count', 'amount'], ''),
    ('farm > net loss', lambda d: neg(family_net(d, 'farm')), ['count', 'amount'], ''),
    ('farm rental > net income', lambda d: pos(family_net(d, 'farm_rental')), ['count', 'amount'], ''),
    ('farm rental > net loss', lambda d: neg(family_net(d, 'farm_rental')), ['count', 'amount'], ''),
    ('unemployment compensation', lambda d: d['ui'].to_numpy(float), ['count', 'amount'], ''),
    ('social security benefits > total', lambda d: d['gross_ss'].to_numpy(float), ['count', 'amount'], ''),
    ('social security benefits > taxable', lambda d: d['ss_taxable'].to_numpy(float), ['count', 'amount'],
     'computed by the section 86 worksheet, never targeted'),
    ('(statutory adjustments > total|total statutory adjustments)', lambda d: d['adjustments'].to_numpy(float),
     ['count', 'amount'], '')]
NOT_COMPARED = ('qualified dividends, rent and royalty separately, other income, net operating loss, gambling, '
                'deductions, taxable income and tax: the file lacks the item or the calculator is needed')
T16_STATUS = {  # SOI's panel: (its short name, the PUF's filing status MARS; None for every return)
    'All returns': ('all returns', None),
    'Returns of married persons filing jointly and returns of surviving spouses': ('joint returns', 2),
    'Returns of single persons': ('single returns', 1),
    'Returns of married persons filing separately': ('married filing separately', 3),
    'Returns of heads of households': ('heads of households', 4)}
T16_AGE = {'Under 26': 0, '26 under 35': 1, '35 under 45': 2, '45 under 55': 3, '55 under 65': 4, '65 and over': 5}


def mirror(file, table_, year):
    """One table of one year from a file of the SOI mirror."""
    t = pd.read_csv(os.path.join(TG.MIRROR, file), dtype=str, keep_default_na=False)
    return t[(t['tax_year'] == str(year)) & (t['table'] == table_)]


def bound(s):
    """An AGI bound as the mirror writes it, as a number."""
    return -np.inf if s == '-Inf' else np.inf if s == 'Inf' else float(s)


def by_size_cells(table_, file, year, pop):
    """Tables 1.4 and 1.7, all returns: one row per published cell of the compared lines, for each AGI class and the
    total."""
    t = mirror(file, table_, year)
    t = t[t['panel'] == 'All returns']
    items = t['item'].str.lower().str.strip()
    rows = []
    for line, fn, stats, note in LINES:
        for st in stats:
            pat = line if (line, st) in [('number of returns', 'count'), ('adjusted gross income less deficit', 'amount')] \
                else f"{line} > {'number of returns' if st == 'count' else 'amount'}"
            hit = t[items.str.fullmatch(pat)]
            if hit['item'].nunique() != 1:
                continue                       # the line is not in this table or year
            for r in hit.itertuples():
                total = r.row_agi_lo == '' and r.row_agi_hi == ''
                if total and not (r.row_label.endswith('total') or r.row_label == 'All returns'):
                    continue
                if not total and (r.row_agi_lo == '' or r.row_agi_hi == ''):
                    continue
                rows.append({'table': table_, 'panel': 'all returns' if pop == 'filers' else 'dependent filers',
                             'row': 'all AGI' if total else r.row_label, 'lo': -np.inf if total else bound(r.row_agi_lo),
                             'hi': np.inf if total else bound(r.row_agi_hi), 'total': total,
                             'line': r.col_group or r.col_label,    # SOI's own name of the line
                             'item': r.item.lower().strip(), 'statistic': st, 'flag': r.flag, 'row_label': r.row_label,
                             'published': np.nan if r.value == '' else float(r.value) * (1000 if st == 'amount' else 1),
                             '_fn': fn, '_pop': pop, 'note': note})
    return rows


def table_16_cells(year):
    """Table 1.6: returns by filing status, the primary filer's age and AGI (the all-AGI column too). The All returns
    panel's under-18 and 18-25 rows are left out, because the file does not split filers under 26 at 18."""
    t = mirror('bysize_returns_marital_age.csv', '1.6', year)
    rows = []
    for r in t[t['panel'].isin(T16_STATUS) & t['row_label'].isin(T16_AGE)].itertuples():
        total = r.col_agi_lo == '' and r.col_agi_hi == ''
        if not total and (r.col_agi_lo == '' or r.col_agi_hi == ''):
            continue
        rows.append({'table': '1.6', 'panel': T16_STATUS[r.panel][0], '_mars': T16_STATUS[r.panel][1], 'row': r.row_label, 'lo': -np.inf if total else bound(r.col_agi_lo),
                     'hi': np.inf if total else bound(r.col_agi_hi), 'total': total,
                     'line': f'Returns, primary filer {r.row_label.lower()}', 'item': r.item.lower().strip(), 'col': r.col_label,
                     'statistic': 'count', 'flag': r.flag, 'row_label': r.row_label,
                     'published': np.nan if r.value == '' else float(r.value), 'note': '', '_pop': 'filers'})
    return rows


def _agi_bins(a, cells):
    """Sorted finite AGI cutoffs from cells and each record's AGI class index. Records with missing AGI are placed in
    an extra slot past the top class so no bracket includes them."""
    edges = np.array(sorted({e for c in cells for e in (c['lo'], c['hi']) if np.isfinite(e)}), float)
    n_bins = len(edges) + 1
    bins = np.where(np.isnan(a), n_bins, np.searchsorted(edges, a, side='right'))
    return edges, bins, n_bins


def _span(edges, n_bins, lo, hi):
    """The slice of AGI classes covered by [lo, hi)."""
    return (0 if not np.isfinite(lo) else int(np.searchsorted(edges, lo, side='left')) + 1,
            n_bins if not np.isfinite(hi) else int(np.searchsorted(edges, hi, side='left')) + 1)


def file_values(cells, df, weights):
    """The file's value of each published cell, under each set of weights, and the records it rests on."""
    if not cells:
        return cells
    filer = df['filer'].to_numpy() == 1
    dep = filer & (df['age_range'].to_numpy() >= common.ADULT_RANGES)
    a, rng, mars = df['agi'].to_numpy(float), df['age_range'].to_numpy(), df['filing_status'].to_numpy()
    t16 = [c for c in cells if c['table'] == '1.6']
    other = [c for c in cells if c['table'] != '1.6']

    # Tables 1.4 and 1.7: assign each record to its AGI class once per population and sum each unique line by class.
    fn_cache = {}
    for pop_name, pmask in (('filers', filer), ('dependent filers', dep)):
        pcells = [c for c in other if c['_pop'] == pop_name]
        if not pcells:
            continue
        edges, bins, n_bins = _agi_bins(a[pmask], pcells)
        n_slots = n_bins + 1   # last slot holds records with missing AGI, excluded from every bracket
        w_p = {nm: w[pmask] for nm, w in weights.items()}
        by_fn = {}
        for c in pcells:
            by_fn.setdefault(id(c['_fn']), []).append(c)
        for fid, fcells in by_fn.items():
            if fid not in fn_cache:
                fn_cache[fid] = fcells[0]['_fn'](df)
            v = fn_cache[fid][pmask]
            nz = v != 0
            bnz = bins[nz]
            rec_b = np.bincount(bnz, minlength=n_slots)
            stats = {c['statistic'] for c in fcells}
            amt = {nm: np.bincount(bins, weights=v * w_p[nm], minlength=n_slots) for nm in weights} if 'amount' in stats else None
            cnt = {nm: np.bincount(bnz, weights=w_p[nm][nz], minlength=n_slots) for nm in weights} if 'count' in stats else None
            for c in fcells:
                b0, b1 = _span(edges, n_bins, c['lo'], c['hi'])
                tbl = amt if c['statistic'] == 'amount' else cnt
                for nm in weights:
                    c[nm] = float(tbl[nm][b0:b1].sum())
                c['records'] = int(rec_b[b0:b1].sum())

    # Table 1.6: sum all filers once by filing status, age group and AGI class.
    # Dependent filers under 26 count in the under-26 row. Those 26 and over are spread over the five older
    # rows in proportion to this table's counts in the same filing status and AGI column. A cell SOI left blank
    # gets no share; its neighbours carry its returns, and merge_combined joins them.
    if t16:
        edges, bins, n_bins = _agi_bins(a[filer], t16)
        n_slots = n_bins + 1
        mars_f = mars[filer].astype(int)
        cell_mars = [int(c['_mars']) for c in t16 if c['_mars'] is not None]
        n_mars = max([int(mars_f.max()) if len(mars_f) else 0] + cell_mars) + 1
        dep_older = max(T16_AGE.values()) + 1
        n_age = dep_older + 1
        age_map = np.arange(common.N_RANGES, dtype=int)
        age_map[common.DEPENDENT_RANGES[0]] = T16_AGE['Under 26']
        age_map[common.DEPENDENT_RANGES[1]] = T16_AGE['Under 26']
        age_map[common.DEPENDENT_RANGES[-1]] = dep_older
        flat = (mars_f * n_age + age_map[rng[filer].astype(int)]) * n_slots + bins
        tot_b = n_mars * n_age * n_slots
        cnt = np.bincount(flat, minlength=tot_b).reshape(n_mars, n_age, n_slots)
        wt = {nm: np.bincount(flat, weights=w[filer], minlength=tot_b).reshape(n_mars, n_age, n_slots) for nm, w in weights.items()}
        older_sum = {}
        for c in t16:
            if c['row'] != 'Under 26' and np.isfinite(c['published']):
                k_ = (c['panel'], c['lo'], c['hi'])
                older_sum[k_] = older_sum.get(k_, 0.0) + c['published']
        for c in t16:
            b0, b1 = _span(edges, n_bins, c['lo'], c['hi'])
            ms, k = (slice(None) if c['_mars'] is None else int(c['_mars'])), T16_AGE[c['row']]
            os_ = older_sum.get((c['panel'], c['lo'], c['hi']), 0.0) if k else 0.0
            sh = c['published'] / os_ if k and os_ > 0 and np.isfinite(c['published']) else 0.0
            for nm in weights:
                c[nm] = float(wt[nm][ms, k, b0:b1].sum() + (sh * wt[nm][ms, dep_older, b0:b1].sum() if k else 0.0))
            c['records'] = int(cnt[ms, k, b0:b1].sum() + (cnt[ms, dep_older, b0:b1].sum() if sh != 0.0 else 0))
    return cells


def soi_errors(year):
    """SOI's coefficients of variation (standard error over value) for Table 1.4, all returns: {(row label, item): CV
    in percent}. Also the cells from which other tables borrow a CV: a cell of another table takes the CV of the Table
    1.4 cell nearest to it in returns and amount."""
    if not os.path.exists(SOI_CV):
        return {}, None
    cv = pd.read_csv(SOI_CV, dtype=str, keep_default_na=False)
    cv = cv[(cv['tax_year'] == str(year)) & (cv['table'] == '1.4') & (cv['panel'] == 'All returns')]
    cv = cv.assign(cv=pd.to_numeric(cv['cv_pct'], errors='coerce'), v=pd.to_numeric(cv['value'], errors='coerce'),
                   item=cv['item'].str.lower().str.strip())
    lookup = {(r.row_label, r.item): r.cv for r in cv.itertuples() if np.isfinite(r.cv)}
    total_row = ~np.isfinite(pd.to_numeric(cv['lo'])) & ~np.isfinite(pd.to_numeric(cv['hi']))   # the table's total row
    d = cv[~total_row & (cv['cv'] > 0) & (cv['v'] > 0)]
    count = d[d['item'].str.endswith('number of returns')]
    n_of = {(r.row_label, r.item[:-len('number of returns')]): r.v for r in count.itertuples()}
    amount = d[d['item'].str.endswith('> amount')]
    paired = [n_of.get((r.row_label, r.item[:-len('amount')])) for r in amount.itertuples()]
    amount = amount.assign(n=paired).dropna(subset=['n'])     # an amount cell lends its CV only if its count is published
    return lookup, {'count': (np.log(count['v'].to_numpy(float)), count['cv'].to_numpy(float)),
                    'amount': (np.log(amount['v'].to_numpy(float) * 1000), np.log(amount['n'].to_numpy(float)),
                               amount['cv'].to_numpy(float))}


def series(cells):
    """The published cells grouped into series along AGI. Each series is (the indices into cells of its AGI classes,
    lowest first; the indices of its all-AGI total). Tables 1.4 and 1.7 have one series per line and statistic; Table
    1.6 one per filing status and age."""
    if not cells:   # a year with no published SOI cells (a projection year) has no series
        return []
    df = pd.DataFrame([{k: c[k] for k in ('table', 'panel', 'row', 'line', 'statistic', 'lo', 'total')} for c in cells])
    out = []
    for tab, part in df.groupby('table', sort=False):
        key = ['panel', 'row', 'statistic'] if tab == '1.6' else ['panel', 'line', 'statistic']
        for _, s in part.groupby(key, sort=False):
            out.append((s[~s['total']].sort_values('lo').index.tolist(), s.index[s['total']].tolist()))
    return out


def target_matcher(t):
    """A test of whether a published number (a count or an amount) is the value of a target of the same kind.
    Matched on the number itself, to half a dollar or half a return, so it holds whatever the target list calls
    its rows. Numbers under 1,000 are not matched; a match by coincidence remains possible."""
    tv = {}
    for st, kinds in [('count', ['units', 'count']), ('amount', ['amount'])]:
        v = t.loc[t['statistic'].isin(kinds), 'value'].to_numpy(float)
        tv[st] = v[np.isfinite(v) & (np.abs(v) >= 1000)]
    return lambda v, st: bool(np.isfinite(v) and abs(v) >= 1000 and np.isclose(tv[st], v, rtol=1e-9, atol=0.5).any())


def relation_to_targets(cells, is_target):
    """Label each published cell by how it relates to the targets. "targeted": the cell is a target. "part of a
    coarser target": in Table 1.4, a run of neighbouring AGI classes that includes the cell adds up to a target's
    value (as the merged top brackets and the business groups do), or, in any table, the cell's all-AGI total is a
    target. "sum of targets": a total whose classes are all covered. Otherwise "not targeted". Blank cells count as
    zero in the runs, because SOI adds their amounts into other cells."""
    for idx, tot in series(cells):
        st = cells[(idx or tot)[0]]['statistic']
        v = np.nan_to_num(np.array([cells[i]['published'] for i in idx], float))
        covered = np.zeros(len(idx), bool)
        if any(is_target(cells[i]['published'], st) for i in tot):
            covered[:] = True
        elif idx and cells[idx[0]]['table'] == '1.4':
            for i in range(len(idx)):
                for j, s in enumerate(np.cumsum(v[i:])):
                    if j > 0 and is_target(s, st):
                        covered[i:i + j + 1] = True
        for k, i in enumerate(idx):
            c = cells[i]
            c['relation'] = 'targeted' if is_target(c['published'], st) else \
                'part of a coarser target' if covered[k] else 'not targeted'
        for i in tot:
            c = cells[i]
            if is_target(c['published'], st):
                c['relation'] = 'targeted'
            else:
                whole = all(cells[i_]['relation'] != 'not targeted' for i_ in idx)
                c['relation'] = 'sum of targets' if idx and whole else 'not targeted'
    return cells


def merge_combined(cells, weights, is_target):
    """Merge each blank cell with its neighbours. SOI leaves a cell blank to protect taxpayers' privacy and adds its
    returns into a neighbouring cell. Which neighbour is not always marked (Table 1.4 marks the receiving cell, Table
    1.6 does not). So a blank cell is merged with the cells on both sides along the AGI classes, and the merged cell
    holds the blank one's returns wherever SOI put them."""
    out = []
    for idx, tot in series(cells):
        out += [cells[i] for i in tot]
        group = list(range(len(idx)))
        for k, i in enumerate(idx):
            if np.isnan(cells[i]['published']):
                for j in (k - 1, k + 1):
                    if 0 <= j < len(idx):
                        old = group[j]
                        group = [group[k] if g == old else g for g in group]
        for g in dict.fromkeys(group):
            members = [cells[i] for i, gg in zip(idx, group) if gg == g]
            if len(members) == 1:
                out.append(members[0])
                continue
            m = dict(members[0])
            m.update(hi=members[-1]['hi'], published=float(np.nansum([x['published'] for x in members])),
                     records=sum(x['records'] for x in members), merged=len(members),
                     _members=[(x['row_label'], x['item'], x['published']) for x in members])
            if m['table'] == '1.6':
                m['col'] = f"{members[0]['col']} through {members[-1]['col']}"
            else:
                m['row'] = f"{members[0]['row']} through {members[-1]['row']}"
            for name in weights:
                m[name] = sum(x[name] for x in members)
            m['relation'] = 'targeted' if is_target(m['published'], m['statistic']) else 'not targeted' if \
                all(x['relation'] == 'not targeted' for x in members) else 'part of a coarser target'
            out.append(m)
    return out


def errors_for(cells, year, notes):
    """Each published cell's standard error. Table 1.4's come from SOI's coefficients of variation (a merged cell's
    parts combined as independent errors). Tables 1.6 and 1.7 borrow the CV of the Table 1.4 cell nearest in number of
    returns (for a count) or in amount and returns (for an amount)."""
    lookup, donors = soi_errors(year)
    if not lookup:
        notes.append(f'No SOI coefficients of variation found ({SOI_CV}): no published cell has an error.')
    count_of = {(c['table'], c['panel'], c['row'], c['line']): c['published'] for c in cells if c['statistic'] == 'count'}
    for c in cells:
        c['se'], c['error source'] = np.nan, 'none'
        if not np.isfinite(c['published']) or c['published'] == 0:
            c['error source'] = 'none (published zero)' if c['published'] == 0 else 'none'
            continue
        if c['table'] == '1.4':
            parts = c.get('_members') or [(c['row_label'], c['item'], c['published'])]
            cvs = [(lookup.get((lab, it)), v) for lab, it, v in parts if np.isfinite(v) and v != 0]
            if cvs and all(cv is not None for cv, _ in cvs):
                c['se'] = float(np.sqrt(sum((cv / 100 * v) ** 2 for cv, v in cvs)))   # v already in dollars
                c['error source'] = 'SOI CV is 0 (sampled in full)' if c['se'] == 0 else \
                    'SOI CV' + (' (merged cells, combined as independent)' if len(cvs) > 1 else '')
            else:
                c['error source'] = 'none (SOI publishes no CV for this cell)'
        elif donors is not None:
            if c['statistic'] == 'count':
                lv, cv = donors['count']
                j = np.argmin(np.abs(lv - np.log(c['published'])))
            else:
                n = count_of.get((c['table'], c['panel'], c['row'], c['line']))
                if n is None or not np.isfinite(n) or n <= 0:
                    c['error source'] = 'none (no published count beside this amount)'
                    continue
                la, ln, cv = donors['amount']
                j = np.argmin((la - np.log(c['published'])) ** 2 + (ln - np.log(n)) ** 2)
            c['se'], c['error source'] = cv[j] / 100 * c['published'], 'CV borrowed from Table 1.4'
    return cells


def published(df, t, w0, w1, notes):
    """Section 3: SOI's published cells beside the file's values, before and after the tilt."""
    year = common.TARGET_YEAR
    weights = {'before': w0, 'after': w1}
    cells = by_size_cells('1.4', TG.FILES['1.4'], year, 'filers')
    if not cells:
        notes.append(f'Table 1.4 for {year} is not in the SOI mirror.')
    c17 = by_size_cells('1.7', 'bysize_dependent_returns.csv', year, 'dependent filers') \
        if os.path.exists(os.path.join(TG.MIRROR, 'bysize_dependent_returns.csv')) else []
    if not c17:
        notes.append(f'Table 1.7 (dependent filers) for {year} is not in the SOI mirror.')
    c16 = table_16_cells(year)
    if not c16:
        notes.append(f'Table 1.6 for {year} is not in the SOI mirror.')
    is_target = target_matcher(t)
    cells = file_values(cells + c17 + c16, df, weights)
    cells = merge_combined(relation_to_targets(cells, is_target), weights, is_target)
    cells = errors_for(cells, year, notes)
    cols = ['table', 'panel', 'row', 'col', 'line', 'statistic', 'published', 'se', 'error source', 'before', 'after',
            'miss', 'miss (%)', 'miss_in_se', 'records', 'merged', 'relation', 'note']
    if not cells:   # a year with no published SOI cells (a projection year)
        return pd.DataFrame(columns=cols)
    p = pd.DataFrame(cells)
    p['miss'] = p['after'] - p['published']
    with np.errstate(divide='ignore', invalid='ignore'):
        p['miss (%)'] = 100 * (p['after'] / p['published'] - 1)
        p['miss_in_se'] = np.where(p['se'] > 0, p['miss'] / p['se'], np.nan)
    p['_z'] = p['miss_in_se'].abs()
    p['_o'] = (p['relation'] != 'not targeted').astype(int)
    p = p.sort_values(['_o', '_z'], ascending=[True, False], na_position='last')
    return p[[c for c in cols if c in p]]


def published_page(p):
    """Section 3 of the page: misses on the cells that are not targeted, by table, and the largest."""
    names = {'1.4': 'Table 1.4, all returns by AGI', '1.6': 'Table 1.6, returns by filing status, age and AGI',
             '1.7': 'Table 1.7, dependent filers by AGI'}
    nt = p[p['relation'] == 'not targeted']
    rows = []
    for tab, s in nt.groupby('table'):
        z = s['miss_in_se'].abs()
        rows.append({'table': names.get(tab, tab), 'cells not targeted': len(s), 'with an error': int(z.notna().sum()),
                     'median miss (standard errors)': z.median(), 'beyond 3 standard errors': int((z > 3).sum()),
                     'error from': ', '.join(sorted(s['error source'].unique()))})
    big = nt[(nt['records'] >= MIN_RECORDS) & nt['miss_in_se'].notna()].head(TOP)
    shown = pd.DataFrame({
        'table': big['table'], 'line': [f'{l}, {pn}' if t_ == '1.6' else l if l.lower() in (
                                            'number of returns', 'adjusted gross income less deficit') else
                                        f"{l} ({'number of returns' if s == 'count' else 'amount'})"
                                        for l, s, t_, pn in zip(big['line'], big['statistic'], big['table'], big['panel'])],
        'AGI': [r if t_ != '1.6' else c for r, c, t_ in zip(big['row'], big.get('col', big['row']), big['table'])],
        'published': [show(v, s) for v, s in zip(big['published'], big['statistic'])],
        'file': [show(v, s) for v, s in zip(big['after'], big['statistic'])],
        'miss (%)': big['miss (%)'].round(1), 'miss (standard errors)': big['miss_in_se'].round(1)})
    return [f"{len(p)} published cells compared; {len(nt)} are not targeted. Not compared: {NOT_COMPARED}.", '',
            table(pd.DataFrame(rows), ',.2f'), '',
            f'The largest misses among cells not targeted (at least {MIN_RECORDS} records in the cell):', '',
            table(shown, ',.1f'), '', 'Full table: report_published.csv.']


# ---- Sections 4 and 5: the standard statistics ----

def dollar_items(df):
    """Every dollar item in the file, in the generation order, then the computed totals."""
    items = [v for v in dict.fromkeys(D.ORDER + DOLLAR_EXTRA) if v in df and v not in DOLLAR_SKIP]
    bad = {v: int(df[v].isna().sum()) for v in items if df[v].isna().any()}
    assert not bad, f'missing dollar values in the file: {bad}'
    return items


def standard_cells(df):
    """The standard cells: all tax units, filers, non-filers, each AGI group and each age range."""
    a, rng = df['agi'].to_numpy(float), df['age_range'].to_numpy()
    filer = df['filer'].to_numpy() == 1
    cells = [('all tax units', np.ones(len(df), bool)), ('filers', filer), ('non-filers', ~filer)]
    cells += [(lab, (a >= lo) & (a < hi)) for lo, hi, lab in AGI_GROUPS]
    cells += [(AGE_PLAIN[lab], rng == k) for k, lab in enumerate(common.AGE_LABELS)]
    return cells


def _cell_list(df, items):
    """Every (cell_name, mask_or_None, col_indices_or_None) evaluated in sections 4 and 5."""
    cells = [(name, None if bool(m.all()) else m, None) for name, m in standard_cells(df)]
    wage = common.wage_group(df['wages'].to_numpy(float))
    some = [items.index(v) for v in ('net_worth', 'total_consumption') if v in items]
    if some:
        cells += [(f'wages {g}', wage == g, some) for _, _, g in common.WAGE_GROUPS]
    return cells


def targeted_variables(tl):
    """The file's variables that some target constrains: the target list's variable column (rows with none, such as
    counts of returns, name no variable)."""
    return set(tl['variable'].dropna().astype(str))


def moves(st, tv):
    """Section 4's table: each standard statistic before and after the reweighting, the variables no target constrains
    first, each group ranked by the move as a share of the gross."""
    m = st.copy()
    with np.errstate(divide='ignore', invalid='ignore'):
        m['change (%)'] = 100 * (m['after'] / m['before'] - 1)
        m['ratio'] = m['after'] / m['before']
        m['change (% of gross)'] = 100 * (m['after'] - m['before']) / m['before gross']
    m['variable targeted somewhere'] = m['variable'].isin(tv)
    m['_k'] = m['change (% of gross)'].abs()
    m = m.sort_values(['variable targeted somewhere', '_k'], ascending=[True, False], na_position='last')
    return m.drop(columns='_k')


def moves_page(m):
    """Section 4 of the page: how many statistics moved by more than 10%, and the largest moves."""
    s = m[(~m['variable targeted somewhere']) & (m['records'] >= MIN_RECORDS)].head(TOP)
    shown = pd.DataFrame({'statistic': s['statistic'], 'item': s['item'], 'cell': s['cell'], 'records': s['records'],
                          'before': [show(v, 'count' if k == 'holders' else 'total') for v, k in zip(s['before'], s['statistic'])],
                          'after': [show(v, 'count' if k == 'holders' else 'total') for v, k in zip(s['after'], s['statistic'])],
                          'change (%)': s['change (%)'].round(1), 'ratio': s['ratio'].round(3),
                          'change (% of gross)': s['change (% of gross)'].round(1)})
    big = m[(m['records'] >= MIN_RECORDS) & (m['change (% of gross)'].abs() > 10)]
    return [f"{len(m)} standard statistics; {len(big)} with at least {MIN_RECORDS} records moved more than 10% "
            f"({int((~big['variable targeted somewhere']).sum())} of them on variables no target constrains).", '',
            'The largest moves on variables no target constrains:', '', table(shown, ',.3f'), '',
            'Full table: report_moves.csv (moves on targeted variables after the others).']


def _chunked_stats(col_arrays, cell_masks, w0, w1, ks, model, w_scaled, chunk=16384):
    """Accumulates weighted totals, gross totals (sum of absolute values), weighted holder counts and unweighted
    record counts across every cell and model, reading the dollar columns in slices of `chunk` records at a time so
    the full file is never copied."""
    n_c, n_m, n_cols, n_rec = len(cell_masks), len(ks), len(col_arrays), len(w0)
    # Rows of the stacked weight block W_buf (for each slice of records):
    #   [0, 2*n_c)             : starting weight (2*ci) and final weight (2*ci + 1) on cell ci
    #   [2*n_c, n_wt)          : each model's scaled weight on cell ci (2*n_c + ci*n_m + ki)
    #   [n_wt, n_wt + n_c)     : unweighted 0/1 membership in cell ci (for total nonzero records)
    #   [n_wt + n_c, n_nz)     : unweighted 0/1 membership in cell ci and model ki (for per-model records)
    n_wt, n_nz = (2 + n_m) * n_c, (3 + 2 * n_m) * n_c
    tot_acc, gross_acc, nz_acc = np.zeros((n_wt, n_cols)), np.zeros((2 * n_c, n_cols)), np.zeros((n_nz, n_cols))
    X_buf, N_buf, W_buf = np.empty((chunk, n_cols)), np.empty((chunk, n_cols)), np.empty((n_nz, chunk))
    for s in range(0, n_rec, chunk):
        e = min(s + chunk, n_rec)
        B = e - s
        Xb, Nb, Wb = X_buf[:B], N_buf[:B], W_buf[:, :B]
        for j, arr in enumerate(col_arrays):
            Xb[:, j] = arr[s:e]
        w0b, w1b = w0[s:e], w1[s:e]
        mod_b, ws_b = (model[s:e], w_scaled[s:e]) if n_m else (None, None)
        ones = np.ones(B, bool)
        for ci, m in enumerate(cell_masks):
            mc = ones if m is None else m[s:e]
            mcf = mc.astype(float)
            Wb[2 * ci], Wb[2 * ci + 1], Wb[n_wt + ci] = w0b * mcf, w1b * mcf, mcf
            for ki, k in enumerate(ks):
                mk = (mc & (mod_b == k)).astype(float)
                Wb[2 * n_c + ci * n_m + ki], Wb[n_wt + n_c + ci * n_m + ki] = ws_b * mk, mk
        tot_acc += Wb[:n_wt] @ Xb
        np.not_equal(Xb, 0.0, out=Nb)
        np.abs(Xb, out=Xb)
        gross_acc += Wb[:2 * n_c] @ Xb
        nz_acc += Wb @ Nb
    return tot_acc, gross_acc, nz_acc


def moves_and_models(df, w0, w1, tv, notes):
    """Sections 4 and 5 together: computes before/after totals per cell, and when the file comes from multiple
    networks evaluates each network on its own rows alone (counting each network's nonzero records directly for both
    holders and totals). Works through the records in slices so it does not hold a full copy of the dollar columns.
    Returns (moves_df, models_df_or_None)."""
    items = dollar_items(df)
    labels = [label(v) for v in items]
    col_arrays = [df[v].to_numpy(float, copy=False) for v in items]

    ks, model, w_scaled = [], None, None
    if 'model' not in df:
        notes.append('The file has no model column: it comes from one trained model, so there is nothing to compare.')
    else:
        model = df['model'].to_numpy()
        found = sorted(pd.unique(model))
        if len(found) < 2:
            notes.append(f'Every record comes from one model ({found[0]}): nothing to compare.')
        else:
            ks = found
            W_tot, w_scaled = w1.sum(), np.zeros(len(df), float)
            for k in ks:
                mk = model == k
                w_scaled[mk] = w1[mk] * (W_tot / w1[mk].sum())

    all_cells = _cell_list(df, items)
    mv_rows, mt_rows, m_cols = [], [], [f'model {k}' for k in ks]
    n_m = len(ks)
    # Group cells that share the same set of dollar columns (all items vs the two-column wage cells) and sum each group
    # in one pass over the file.
    by_cols = {}
    for cell, m, cols in all_cells:
        by_cols.setdefault(None if cols is None else tuple(cols), []).append((cell, m))
    for ckey, group in by_cols.items():
        c_idx = list(range(len(items))) if ckey is None else list(ckey)
        tot_acc, gross_acc, nz_acc = _chunked_stats(
            [col_arrays[c] for c in c_idx], [m for _, m in group], w0, w1, ks, model, w_scaled)
        n_c, n_wt = len(group), (2 + n_m) * len(group)
        for ci, (cell, _) in enumerate(group):
            hold, tot, gross, rec = nz_acc[2 * ci:2 * ci + 2], tot_acc[2 * ci:2 * ci + 2], gross_acc[2 * ci:2 * ci + 2], nz_acc[n_wt + ci]
            a_m, b_m = 2 * n_c + ci * n_m, 2 * n_c + (ci + 1) * n_m
            min_rec = nz_acc[n_wt + n_c + ci * n_m:n_wt + n_c + (ci + 1) * n_m].min(0) if n_m else None
            for j, c in enumerate(c_idx):
                lab, var, rj = labels[c], items[c], int(round(rec[j]))
                mv_rows.append({'statistic': 'holders', 'item': lab, 'variable': var, 'cell': cell, 'records': rj,
                                'before': hold[0, j], 'after': hold[1, j], 'before gross': hold[0, j], 'after gross': hold[1, j]})
                mv_rows.append({'statistic': 'total', 'item': lab, 'variable': var, 'cell': cell, 'records': rj,
                                'before': tot[0, j], 'after': tot[1, j], 'before gross': gross[0, j], 'after gross': gross[1, j]})
                if n_m:
                    mrj = int(round(min_rec[j]))
                    for st_n, pooled, arr, pg in (('holders', hold[1, j], nz_acc[a_m:b_m, j], hold[1, j]),
                                                  ('total', tot[1, j], tot_acc[a_m:b_m, j], gross[1, j])):
                        mt_rows.append({'statistic': st_n, 'item': lab, 'variable': var, 'cell': cell, 'records': rj,
                                        'pooled': pooled, **dict(zip(m_cols, arr)),
                                        'pooled gross': pg, 'fewest records in a model': mrj})

    mv = moves(pd.DataFrame(mv_rows), tv)
    if not n_m:
        return mv, None

    st = pd.DataFrame(mt_rows)
    vals = st[m_cols].to_numpy(float)
    with np.errstate(divide='ignore', invalid='ignore'):   # measured against the gross of all the records, as in section 4
        st['gap (% of gross)'] = 100 * (vals.max(1) - vals.min(1)) / st['pooled gross'].to_numpy(float)
    st['variable targeted somewhere'] = st['variable'].isin(tv)
    cols_out = ['statistic', 'item', 'variable', 'cell', 'records', 'pooled', *m_cols, 'pooled gross',
                'gap (% of gross)', 'fewest records in a model', 'variable targeted somewhere']
    st = st[cols_out]
    st['_g'] = st['gap (% of gross)']
    st = st.sort_values(['variable targeted somewhere', '_g'], ascending=[True, False], na_position='last')
    notes.append(f'Models: {", ".join(str(k) for k in ks)}; each model\'s records are scaled up to the whole '
                 f"file's weight after the tilt.")
    return mv, st.drop(columns='_g')


def models_page(mt, notes):
    """Section 5 of the page: the median gap between networks, and the largest gaps."""
    if mt is None:
        return [f'- {n}' for n in notes]
    ks = [c for c in mt.columns if c.startswith('model ')]
    s = mt[(~mt['variable targeted somewhere']) & (mt['fewest records in a model'] >= MIN_RECORDS)].head(TOP)
    shown = pd.DataFrame({'statistic': s['statistic'], 'item': s['item'], 'cell': s['cell'],
                          **{k: [show(v, 'count' if t_ == 'holders' else 'total') for v, t_ in zip(s[k], s['statistic'])]
                             for k in ks}, 'gap (% of gross)': s['gap (% of gross)'].round(1)})
    ok = mt[mt['fewest records in a model'] >= MIN_RECORDS]['gap (% of gross)']
    return [f'Median gap {ok.median():.1f}%; {int((ok > 10).sum())} of {len(ok)} statistics (at least {MIN_RECORDS} '
            f'records in each model) differ by more than 10% between models.', '',
            'The largest gaps on variables no target constrains:', '', table(shown, ',.1f'), ''] + \
        [f'- {n}' for n in notes] + ['', 'Full table: report_models.csv.']


# ---- The overall table ----

def git(*args):
    """The output of a git command in the pipeline folder, or '' if it fails."""
    try:
        return subprocess.run(['git', '-C', common.PIPELINE, *args], capture_output=True, text=True, timeout=60).stdout.strip()
    except (OSError, subprocess.SubprocessError):
        return ''


def overall(df, t, th, w0, w1, run, tl):
    """The page's first table: the records, units, targets and misses, how far the weights moved, and the run's
    settings, inputs and code."""
    ess = SV.effective_sample
    f = w1 / w0
    commit = git('rev-parse', 'HEAD')
    dirty = git('status', '--porcelain', '--', '.')
    vint = 'not recorded in the target list'
    for c in ('vintage', 'vintages'):
        if c in tl and tl[c].notna().any():
            vint = '; '.join(sorted(tl[c].dropna().astype(str).unique()))
    n = th['flag'].value_counts() if len(th) else pd.Series(dtype=int)
    rows = [('records', f'{len(df):,}'),
            ('units, after the tilt (millions)', f'{w1.sum() / 1e6:,.2f}'),
            ('targets', f'{len(t)}'), ('targets more than 1 se from their value', f"{int(t['over_1_se'].sum())}"),
            ('thin cells: stops, warnings', f"{n.get('stop', 0)}, {n.get('warning', 0)}"),
            ('effective sample kept (%)', f'{100 * ess(w1) / ess(w0):.2f}'),
            ('KL move (nats)', f'{SV.kl_move(w0, w1):.4f}'),
            ('weight factor, 1st and 99th percentiles', f'{np.quantile(f, 0.01):.3f}, {np.quantile(f, 0.99):.3f}'),
            ('records moved more than tenfold up, down', f'{int((f > 10).sum())}, {int((f < 0.1).sum())}'),
            ('settings file', os.environ.get('REBUILD_SETTINGS', os.path.join(common.PIPELINE, 'settings.json'))),
            ('target configuration', str(common.SETTINGS.get('targets_config', common.SETTINGS.get('tilt', {})
                                                             .get('targets_config', 'not named in the settings')))),
            ('expanded target list', f'{run}/targets.csv'),
            ('code commit', (commit or 'unknown') + (' (with uncommitted changes in the pipeline)' if dirty else '')),
            ('vintages read', vint), ('run folder', run)]
    if 'model' in df:
        rows.insert(1, ('records by model', ', '.join(f'{k}: {v:,}' for k, v in df['model'].value_counts().sort_index().items())))
    return pd.DataFrame(rows, columns=['', 'value'])


# ---- The page ----

def non_micro_page(run):
    """Section 6 of the page: the non-microdata imputations' checks, as tilt.py wrote them to non_micro_checks.md."""
    lines = open(f'{run}/non_micro_checks.md').read().split('\n')[2:]   # the page less its title
    return [('#' + x) if x.startswith('## ') else x for x in lines]


def main():
    run = out = common.TILT
    year = common.TARGET_YEAR
    os.makedirs(out, exist_ok=True)
    # 1. Read the year's file, the fit table and the target list.
    df, fit, tl = read_run(run, year)
    w0, w1 = df['weight_start'].to_numpy(float), df['weight'].to_numpy(float)

    # 2. Build each section's table. n1, n3 and n5 collect notes for sections 1, 3 and 5.
    n1, n3, n5 = [], [], []
    t = target_table(fit, tl, n1)
    th = thin_cells(t)
    p = published(df, t, w0, w1, n3)
    tv = targeted_variables(tl)
    mv, mt = moves_and_models(df, w0, w1, tv, n5)
    ov = overall(df, t, th, w0, w1, run, tl)

    # 3. Write the tables, then the page.
    t.to_csv(f'{out}/report_targets.csv', index=False)
    th.to_csv(f'{out}/report_thin_cells.csv', index=False)
    p.to_csv(f'{out}/report_published.csv', index=False)
    mv.to_csv(f'{out}/report_moves.csv', index=False)
    if mt is not None:
        mt.to_csv(f'{out}/report_models.csv', index=False)
    ov.to_csv(f'{out}/report_overall.csv', index=False)
    notes = lambda ns: ([''] + [f'- {n}' for n in ns]) if ns else []
    text = [f'# The {year} run', '', f'Written {datetime.date.today()} from {run}. Dollars are nominal {year} '
            f'dollars. Each section has a full table beside this page.', '',
            '## Overall', '', ov.to_markdown(index=False), '',
            '## 1. Targets', ''] + target_page(t, n1) + ['', '## 2. Thin cells', ''] + thin_page(th) + \
        ['', '## 3. Published numbers not targeted', ''] + published_page(p) + notes(n3) + \
        ['', '## 4. What the tilt moved', ''] + moves_page(mv) + \
        ['', '## 5. Model disagreement', ''] + models_page(mt, n5) + \
        ['', '## 6. Non-microdata imputations: published checks (reported only)', ''] + non_micro_page(run) + ['']
    open(f'{out}/report.md', 'w').write('\n'.join(text))
    common.say('\n'.join(text))


if __name__ == '__main__':
    main()
