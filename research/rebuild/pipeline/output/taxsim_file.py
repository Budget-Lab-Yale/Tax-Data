"""The year file written as the file Tax-Simulator reads: tax_units_<year>.csv (and .parquet). "Production" is the
Tax-Data pipeline that Tax-Simulator reads today; this file has production's 188 columns, in its order and with its
conventions for missing values, followed by the year file's national income columns (national_income/final.py), which
Tax-Simulator does not read. Most columns come from the tax calculator's input converter
(shared/calculator_input.py); the rest are made here, and a few rules follow production's conventions. Records with a
weight of 0 or less are left out, as in production. Reads <tilt>/file_<year>.parquet and writes <out>/taxsim/<run>/,
with TAXSIM_FILE_COLUMNS.csv (where each column comes from) and taxsim_file_notes.txt (how many records each rule
touched). FEATURES.md, "6. Output", describes the file.
"""
import os
import sys

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.compute as pc
import pyarrow.csv as pcsv
import pyarrow.parquet as pq

from national_income import final as NIF
from shared import calculator_input as C
from shared import common

Y = common.TARGET_YEAR
INPUT = f'{common.TILT}/file_{Y}.parquet'
OUT = f'{common.OUT}/taxsim/{common.RUN}'

# ---- The columns ----

# Production's 188 columns, in its order (Tax-Data vintage 2026100117_review_fixes, tax_units_2019.csv).
PRODUCTION_COLUMNS = (
    'id weight filer dep_status filing_status male1 male2 age1 age2 blind1 blind2 parent_rank n_dep dep_age1 dep_age2 '
    'dep_age3 dep_ssn1 dep_ssn2 dep_ssn3 n_dep_ctc dep_ctc1 dep_ctc2 dep_ctc3 n_dep_eitc wages wages1 wages2 ot ot1 '
    'ot2 tips tips1 tips2 tips_lh1 tips_lh2 ei_prior_yr trad_contr_er1 trad_contr_er2 txbl_int exempt_int div_ord '
    'div_pref state_ref alimony divorce_year sole_prop sole_prop1 sole_prop2 wagebill_sole_prop sstb_sole_prop kg_st '
    'kg_lt kg_lt_years_held kg_lt_basis kg_1250 kg_collect other_gains txbl_ira_dist gross_pens_dist txbl_pens_dist '
    'part_active part_active_loss part_passive part_passive_loss part_179 part_se part_se1 part_se2 wagebill_part '
    'sstb_part scorp_active scorp_active_loss scorp_passive scorp_passive_loss scorp_179 wagebill_scorp sstb_scorp '
    'rent rent_loss estate estate_loss farm farm1 farm2 wagebill_farm sstb_farm ui gross_ss nols other_inc ed_exp '
    'hsa_contr trad_contr_ira sl_int_ded keogh_contr se_health early_penalty alimony_exp tuition_ded dpad char_cash '
    'char_noncash other_above_ded auto_int_exp med_exp salt_inc_sales salt_prop salt_pers first_mort_bal '
    'second_mort_bal first_mort_year second_mort_year first_mort_int second_mort_int prim_mort_share inv_int_exp '
    'casualty_exp job_exp tax_prep_exp other_misc_exp other_item_exp amt_nols amt_ftc excess_ptc ftc care_exp aoc_exp '
    'llc_exp old_cred savers_cred res_energy_cred gbc prior_yr_cred other_nonref net_ptc recapture_tax ira_penalty '
    'c_clothing c_motor_vehicles c_durables c_other_nondurables c_food_off_premises c_gasoline c_housing_utilities '
    'c_other_services_health value.cash value.equities value.bonds value.dc value.db value.life_ins value.annuities '
    'value.trusts value.other_fin value.pass_throughs value.primary_home value.other_home value.re_fund '
    'value.other_nonfin value.primary_mortgage value.other_mortgage value.credit_lines value.credit_cards '
    'value.installment_debt value.other_debt basis.primary_home basis.other_home basis.re_fund basis.pass_throughs '
    'basis.equities accruals.equities accruals.pass_throughs accruals.primary_home accruals.other_home '
    'accruals.re_fund accruals.dc accruals.trusts q_death1 q_death2 forbes_flag forbes_source_year forbes_rank '
    'forbes_name forbes_source_category forbes_rank_group forbes_donor_id forbes_net_worth forbes_fiscal_income'
).split()
assert len(PRODUCTION_COLUMNS) == 188 and len(set(PRODUCTION_COLUMNS)) == 188

# Capital gains as Tax-Simulator reads them. kg_st and kg_lt are this year's short-term and long-term net gain or loss
# (kg_lt with capital gain distributions), before the losses carried over from earlier years; the two carryovers are
# columns of their own, positive amounts, placed after kg_lt. The calculator subtracts each carryover from its own term
# before netting the two, as on Schedule D lines 6 and 14. Production's kg_st and kg_lt (the PUF's P22250 and P23250)
# are also this year's nets; production has no carryover columns. The calculator converter keeps Schedule D lines 7
# and 15 for the rebuild's own tax step, whose pinned calculator does not subtract carryovers (FEATURES.md, "6. Output").
CARRYOVERS = ['kg_st_carryover', 'kg_lt_carryover']
_after_kg_lt = PRODUCTION_COLUMNS.index('kg_lt') + 1
FILE_COLUMNS = PRODUCTION_COLUMNS[:_after_kg_lt] + CARRYOVERS + PRODUCTION_COLUMNS[_after_kg_lt:]
# The year file's columns the four capital gains columns are made from.
KG_FROM_FILE = ['kg_st_this_year', 'kg_lt_this_year', 'kg_dist', *CARRYOVERS]
# Each capital gains column's status, where it comes from in the year file, and what it is.
KG_COLUMNS = {
    'kg_st': ('renamed', 'kg_st_this_year (kg_st + kg_st_carryover) [converter, for the rebuild\'s own tax step: kg_st, '
              'Schedule D line 7]',
              'this year\'s short-term net gain or loss, before the loss carried over from earlier years (on a PUF '
              'record, P22250)'),
    'kg_lt': ('computed', 'kg_lt_this_year + kg_dist (kg_lt + kg_lt_carryover + kg_dist) [converter, for the rebuild\'s '
              'own tax step: kg_lt + kg_dist, Schedule D line 15 with distributions]',
              'this year\'s long-term net gain or loss, before the loss carried over from earlier years (on a PUF '
              'record, P23250), plus capital gain distributions reported on Form 1040 (E01100), which are long-term'),
    'kg_st_carryover': ('same', 'kg_st_carryover (prep/loss_carryover.py)',
                        'short-term capital loss carried over from earlier years, zero or positive'),
    'kg_lt_carryover': ('same', 'kg_lt_carryover (prep/loss_carryover.py)',
                        'long-term capital loss carried over from earlier years, zero or positive'),
}

# Production columns that Tax-Simulator's R model (main, 145a80eb1) never names in its code. It reads every other
# column, and checks by name the columns each calculation requires.
NOT_READ_BY_R = set(
    'parent_rank part_se nols prim_mort_share c_clothing c_motor_vehicles c_durables c_other_nondurables '
    'c_food_off_premises c_gasoline c_housing_utilities c_other_services_health q_death1 q_death2'.split()
    + [c for c in PRODUCTION_COLUMNS if c.startswith(('value.', 'basis.', 'accruals.', 'forbes_'))])

CONSUMPTION = ['c_clothing', 'c_motor_vehicles', 'c_durables', 'c_other_nondurables', 'c_food_off_premises',
               'c_gasoline', 'c_housing_utilities', 'c_other_services_health']
FORBES_DEFAULTS = {'forbes_flag': 0, 'forbes_source_year': np.nan, 'forbes_rank': np.nan, 'forbes_name': np.nan,
                   'forbes_source_category': np.nan, 'forbes_rank_group': np.nan, 'forbes_donor_id': np.nan,
                   'forbes_net_worth': np.nan, 'forbes_fiscal_income': np.nan}
# The forbes_* columns on the Forbes records (billionaire = 1), filled as production fills them: what each holds.
FORBES_ON_LIST = {'forbes_flag': '1', 'forbes_source_year': 'the list\'s year (settings tilt.top.billionaire_lists; '
                                                            'after the last list, the last list\'s year)',
                  'forbes_rank': 'billionaire_rank, the unit\'s rank on the list',
                  'forbes_name': 'forbes_uri, the list\'s identifier of the unit', 'forbes_net_worth': 'net_worth'}
FLAGS = ['blind1', 'blind2', 'dep_ssn1', 'dep_ssn2', 'dep_ssn3', 'dep_ctc1', 'dep_ctc2', 'dep_ctc3',
         'sstb_sole_prop', 'sstb_part', 'sstb_scorp', 'sstb_farm']   # 0/1 flags, written TRUE/FALSE as production writes them
INTEGERS = ['id', 'filer', 'dep_status', 'filing_status', 'male1', 'age1', 'parent_rank', 'n_dep', 'n_dep_ctc',
            'n_dep_eitc', 'tips_lh1', 'tips_lh2', 'nols', 'forbes_flag']
NULLABLE_INTEGERS = ('age2', 'male2', 'dep_age1', 'dep_age2', 'dep_age3', 'divorce_year')

# EXTRA: the columns made here rather than by calculator_input.convert, as (status, where the column comes from).
# RULES: the rules applied on top of the converter. Both are written into TAXSIM_FILE_COLUMNS.csv.
EXTRA = {
    'male2': ('computed', 'sex_spouse == 1 (1 man, 0 woman); missing without a spouse, as production'),
    'parent_rank': ('same', 'parent_rank (non-microdata imputations, production\'s method)'),
    'n_dep_ctc': ('same', 'n_dep_ctc (the PUF\'s child credit children, N24, held to 3)'),
    'part_se': ('same', 'part_se (Schedule SE earnings other than Schedules C and F, read from the PUF\'s reported tax, '
                'can be negative: earn_split.part_se_from_schedule_se; production\'s formula, (E30400 + E30500) / 0.9235 less '
                'Schedules C and F on partnership returns, stops at the wage base and counts the spouse\'s earnings twice)'),
    'nols': ('zero', '0, as production writes it (no source in either)'),
    'prim_mort_share': ('computed', 'value.primary_mortgage / (value.primary_mortgage + value.other_mortgage) from the drawn '
                        'balance sheet, each balance read as at least 0; 1 where there is no mortgage (production\'s default); production imputes '
                        'it from the SCF by a forest. Tax-Simulator does not read it'),
    **{c: ('same', f'{c} (consumption, CEX)') for c in CONSUMPTION},
    **{c: ('default', 'production\'s value for an ordinary record (' + ('0' if c == 'forbes_flag' else 'missing') +
           '); on the Forbes list\'s records (billionaire = 1, only in a year with a list) '
           + FORBES_ON_LIST.get(c, 'missing') + '. Tax-Simulator does not read it')
       for c in FORBES_DEFAULTS},
}
RULES = {
    'age1': 'age1; for dependent filers (age1 -1) dep_filer_age, drawn by the non-microdata imputations '
            '(production gives every record an age)',
    'male1': 'sex_primary == 1; for dependent filers dep_filer_sex == 1',
    'age2': 'age2; missing without a spouse',
    'blind2': 'blind2; missing without a spouse, as production',
    'q_death2': 'q_death2; missing without a spouse (the file\'s -1), as production',
    'dep_ssn1': 'dep_ssn1 (dollars.py, from the drawn CPS status); missing where dep_age1 is missing, as production',
    'dep_ssn2': 'as dep_ssn1', 'dep_ssn3': 'as dep_ssn1',
    'dep_ctc1': 'dep_ctc1 (non-microdata imputations); missing where dep_age1 is missing, as production',
    'dep_ctc2': 'as dep_ctc1', 'dep_ctc3': 'as dep_ctc1',
    'divorce_year': '0 where alimony is received or paid, else missing (production\'s rule). Tax-Simulator counts '
                    'alimony only with a divorce year before 2019',
    'kg_lt_years_held': 'kg_lt_years_held; missing where kg_lt (this year\'s long-term net with capital gain '
                        'distributions) is 0, as production; 0 where kg_lt is not 0 but the file has no holding period '
                        '(for example capital gain distributions alone): Tax-Simulator then makes no indexing '
                        'adjustment, which current law does not have',
    'kg_lt_basis': 'kg_lt_basis; missing where kg_lt is 0; 0 where the holding period is set to 0 (above)',
}


# The cost bases taken from the year file in place of the converter's.
BASIS_FROM_FILE = ['basis.equities', 'basis.pass_throughs', 'basis.primary_home', 'basis.other_home', 'basis.re_fund']


# ---- Building the frame ----

def build(f, unread_nulls=None, col_order=None):
    """The 188-column frame, with the flags still 1/0/NaN, and a list of notes on how many records each rule touched.
    f holds the year file's live records."""
    # 1. Convert the file with the calculator's input converter, keeping the columns as arrays to avoid an extra copy.
    out, notes = C.convert_dict(f, unread_nulls=unread_nulls, col_order=col_order)
    x = lambda c: f[c].to_numpy(float)
    n = len(f)
    w = x('weight')
    wm = lambda m: f'{int(m.sum()):,} records, {w[m].sum() / 1e6:,.3f} million units'

    # 2. The primary filer has an age and a sex on every record; dependent filers take the imputed ones.
    dep = x('age_range') >= common.ADULT_RANGES
    assert (dep == (x('age1') == -1)).all(), 'age1 is -1 exactly on the dependent filers: not so'
    a1 = np.where(dep, x('dep_filer_age'), x('age1'))
    assert (a1 >= 0).all(), f'records with no primary age after the dependent filers\' ages: {(a1 < 0).sum()}'
    out['age1'] = a1
    s1 = np.where(dep, x('dep_filer_sex'), x('sex_primary'))
    assert np.isin(s1, [1, 2]).all(), f'primary sex outside 1-2 on {(~np.isin(s1, [1, 2])).sum()} records'
    out['male1'] = (s1 == 1).astype(float)
    notes.append(f'dependent filers given dep_filer_age and dep_filer_sex: {wm(dep)}; ages {a1[dep].min():.0f} to '
                 f'{a1[dep].max():.0f}')

    # 3. The spouse's columns are missing without a spouse, as in production.
    spouse = x('age2') >= 0
    joint = x('filing_status') == 2
    notes.append(f'joint returns with no spouse age: {wm(joint & ~spouse)} (age2, male2, blind2, q_death2 missing '
                 'there; Tax-Simulator reads a missing age2 as under 65); spouse age on a return that is not joint: '
                 f'{wm(~joint & spouse)}')
    sx2 = x('sex_spouse')
    assert np.isin(sx2[spouse], [1, 2]).all(), 'a spouse with no sex'
    out['male2'] = np.where(spouse, (sx2 == 1).astype(float), np.nan)
    b2 = x('blind2')
    notes.append(f'blind2 set on records without a spouse (made missing): {wm(~spouse & (b2 == 1))}')
    out['blind2'] = np.where(spouse, b2, np.nan)
    qd2 = x('q_death2')
    notes.append(f'q_death2 at or above 0 on records without a spouse (made missing): {wm(~spouse & (qd2 >= 0))}')
    out['q_death2'] = np.where(spouse & (qd2 >= 0), qd2, np.nan)
    notes.append(f'q_death2 missing on records with a spouse: {wm(spouse & (qd2 < 0))}')
    qd1 = x('q_death1')
    assert ((qd1 >= 0) & (qd1 <= 1)).all(), 'q_death1 outside 0-1'

    # 4. A dependent's columns are missing where there is no such dependent.
    nd = x('n_dep')
    for k in (1, 2, 3):
        has = ~np.isnan(out[f'dep_age{k}'])
        for c in (f'dep_ssn{k}', f'dep_ctc{k}'):
            v = x(c)
            gap = has & ~np.isin(v, [0, 1])
            notes.append(f'{c}: dependent present (dep_age{k}) but no 0/1 value in the file: {wm(gap)}'
                         + ('; set to 1 (has a number), the status of nearly every dependent' if c.startswith('dep_ssn')
                            else '; set to 0 (not eligible)'))
            v = np.where(gap, 1.0 if c.startswith('dep_ssn') else 0.0, v)
            out[c] = np.where(has, v, np.nan)
        notes.append(f'n_dep >= {k} but no dep_age{k}: {wm((nd >= k) & ~has)}; dep_age{k} but n_dep < {k}: '
                     f'{wm((nd < k) & has)} (left as in the file)')
    out['n_dep_ctc'] = x('n_dep_ctc')
    for c in ('n_dep_ctc', 'n_dep_eitc'):   # the PUF allows more credit children than dependents; kept
        notes.append(f'{c} above n_dep (left as drawn): {wm(out[c] > nd)}')

    # 5. The divorce year: 0 with alimony, else missing, as in production.
    al = (x('alimony') != 0) | (x('alimony_exp') != 0)
    out['divorce_year'] = np.where(al, 0.0, np.nan)
    notes.append(f'divorce_year 0 (alimony received or paid): {wm(al)}')

    # 6. Capital gains: this year's short-term and long-term nets in place of the converter's Schedule D lines 7 and
    #    15, and the two carryovers. Each net less its carryover must give the converter's line. Long-term gains'
    #    holding period and basis are then missing where the long-term gain is 0, as in production.
    sched_d = {'st': out['kg_st'], 'lt': out['kg_lt']}
    out['kg_st'] = x('kg_st_this_year')
    out['kg_lt'] = x('kg_lt_this_year') + x('kg_dist')
    for t in ('st', 'lt'):
        co = x(f'kg_{t}_carryover')
        assert (co >= 0).all(), f'kg_{t}_carryover below zero on {int((co < 0).sum()):,} records'
        out[f'kg_{t}_carryover'] = co
        gap = np.abs(out[f'kg_{t}'] - co - sched_d[t])
        assert gap.max() <= 1e-6 * max(1.0, np.abs(sched_d[t]).max()), f'kg_{t} less its carryover is not line ' \
            f'{7 if t == "st" else 15} (largest gap ${gap.max():.2e})'
        notes.append(f'kg_{t}: this year\'s net; carryover above 0 on {wm(co > 0)}, ${(w * co).sum() / 1e9:,.2f} '
                     f'billion; net less carryover against Schedule D, largest gap ${gap.max():.2e}; zero on one and '
                     f'not the other: {wm((out[f"kg_{t}"] == 0) != (sched_d[t] == 0))}')
    kg_lt = out['kg_lt']
    yrs, basis = x('kg_lt_years_held'), x('kg_lt_basis')
    none = (kg_lt != 0) & (yrs < 0)
    notes.append(f'kg_lt not 0 but no holding period in the file (holding period and basis set to 0): {wm(none)}, '
                 f'${(w * kg_lt)[none].sum() / 1e9:,.2f} billion of kg_lt; of these with kg_dist alone '
                 f'{int((none & (x("kg_lt_this_year") == 0)).sum()):,} records')
    stray = (kg_lt == 0) & (yrs >= 0)
    notes.append(f'kg_lt 0 but a holding period in the file (made missing): {wm(stray)}')
    out['kg_lt_years_held'] = np.where(kg_lt == 0, np.nan, np.where(none, 0.0, yrs))
    out['kg_lt_basis'] = np.where(kg_lt == 0, np.nan, np.where(none, 0.0, basis))

    # 7. Check that the flags are 0 or 1 in the file.
    for c in ('blind1', 'sstb_sole_prop', 'sstb_part', 'sstb_scorp', 'sstb_farm'):
        assert np.isin(out[c], [0, 1]).all(), f'{c}: a value other than 0/1'

    # 8. The rest of production's columns: parent rank, partnership self-employment income, net operating losses,
    #    the primary mortgage's share, consumption and the Forbes columns.
    out['parent_rank'] = x('parent_rank')
    assert ((out['parent_rank'] >= 1) & (out['parent_rank'] <= 100)).all()
    out['part_se'] = x('part_se')
    out['nols'] = np.zeros(n)
    pm, om = np.maximum(x('value.primary_mortgage'), 0), np.maximum(x('value.other_mortgage'), 0)   # a few drawn balances are just below 0
    tot = pm + om
    out['prim_mort_share'] = np.where(tot > 0, np.divide(pm, tot, out=np.ones(n), where=tot > 0), 1.0)
    notes.append(f'mortgage balances below 0 (read as 0 for prim_mort_share): {wm((x("value.primary_mortgage") < 0) | (x("value.other_mortgage") < 0))}')
    for c in CONSUMPTION:
        out[c] = x(c)
    for c, v in FORBES_DEFAULTS.items():
        out[c] = np.full(n, v, dtype=float)
    bil = x('billionaire') == 1
    if bil.any():
        lists = common.SETTINGS['tilt']['top']['billionaire_lists']
        # The list's year: the year's own list or, after the last list, the last list's year.
        last = max((int(y) for y in lists), default=None)
        list_year = float(Y) if str(Y) in lists else (float(last) if last is not None and Y > last else np.nan)
        out['forbes_flag'] = np.where(bil, 1.0, 0.0)
        out['forbes_source_year'] = np.where(bil, list_year, np.nan)
        out['forbes_rank'] = np.where(bil, x('billionaire_rank'), np.nan)
        out['forbes_name'] = np.where(bil, f['forbes_uri'].astype(str).to_numpy(), None).astype(object)
        out['forbes_net_worth'] = np.where(bil, x('net_worth'), np.nan)
    notes.append(f'Forbes list records (billionaire = 1), forbes_* columns filled: {wm(bil)}')

    # 9. The cost bases: the file's own, which hold each drawn gain to at most the asset's value.
    for c in BASIS_FROM_FILE:
        notes.append(f'{c}: the file\'s column in place of the converter\'s; records that differ: '
                     f'{wm(np.abs(out[c] - x(c)) > 0.5)}')
        out[c] = x(c)

    g = pd.DataFrame({c: out[c] for c in FILE_COLUMNS})
    return g, notes


# ---- Checking and writing ----

def check(g):
    """Checks on the finished frame: codes, identities (each total equals the sum of its two people's parts), and
    missing values only where production has them. Returns notes."""
    msgs = []
    allowed_missing = {'male2', 'age2', 'blind2', 'q_death2', 'divorce_year', 'kg_lt_years_held', 'kg_lt_basis',
                       *[f'dep_{p}{k}' for p in ('age', 'ssn', 'ctc') for k in (1, 2, 3)],
                       *[c for c in FORBES_DEFAULTS if c != 'forbes_flag']}
    bad = [c for c in g.columns if c not in allowed_missing and g[c].isna().any()]
    assert not bad, f'missing values where production has none: {bad}'
    for c, ok in [('filer', [0, 1]), ('dep_status', [0, 1]), ('male1', [0, 1]),
                  ('n_dep', [0, 1, 2, 3]), ('n_dep_ctc', [0, 1, 2, 3]), ('n_dep_eitc', [0, 1, 2, 3]),
                  ('tips_lh1', [0, 1]), ('tips_lh2', [0, 1])]:
        assert g[c].isin(ok).all(), f'{c}: a value outside {ok}'
    assert (g['weight'] > 0).all(), 'a weight of 0 or less'
    assert ((g['dep_status'] == 1) <= (g['filer'] == 1)).all(), 'a dependent filer who does not file'
    for tot, a, b in [('wages', 'wages1', 'wages2'), ('tips', 'tips1', 'tips2'), ('ot', 'ot1', 'ot2'),
                      ('sole_prop', 'sole_prop1', 'sole_prop2'), ('farm', 'farm1', 'farm2'),
                      ('part_se', 'part_se1', 'part_se2')]:
        gap = (g[tot] - g[a] - g[b]).abs().max()
        msgs.append(f'{tot} = {a} + {b}: largest gap ${gap:.2e}')
        assert gap <= 1e-6 * max(1.0, g[tot].abs().max()), f'{tot} != {a} + {b}'
    for k in (1, 2):
        assert (g[f'tips{k}'] <= g[f'wages{k}'] + 1e-6).all() and (g[f'ot{k}'] <= g[f'wages{k}'] + 1e-6).all()
    for k in (1, 2, 3):
        has = g[f'dep_age{k}'].notna()
        assert (g[f'dep_ssn{k}'].notna() == has).all() and (g[f'dep_ctc{k}'].notna() == has).all()
    spouse = g['age2'].notna()
    assert (g['male2'].notna() == spouse).all() and (g['blind2'].notna() == spouse).all()
    assert ((g['kg_lt'] != 0) == g['kg_lt_years_held'].notna()).all()
    msgs.append('codes, identities and missing-value pattern: as production')
    return msgs


def _as_float(s):
    """Return a series as a 64-bit float array, reusing the existing buffer when possible."""
    return s.to_numpy(float, copy=False) if isinstance(s.dtype, np.dtype) else s.to_numpy(float, na_value=np.nan)


def write_csv(g, path):
    """Production's text form: NA for missing, TRUE/FALSE flags, whole numbers without a decimal point.
    Builds an Arrow table (storing flags and all-missing columns as small lookup dictionaries instead of repeated
    strings) and writes it with PyArrow's multi-threaded CSV writer."""
    n = len(g)
    flag_set, int_set, null_int_set = set(FLAGS), set(INTEGERS), set(NULLABLE_INTEGERS)
    flag_dict, na_dict = pa.array(['FALSE', 'TRUE', 'NA']), pa.array(['NA'])
    na_codes = pa.array(np.zeros(n, dtype=np.int8))
    cols = {}
    for c in g.columns:
        s = g[c]
        if c in flag_set:
            v = _as_float(s)
            codes = np.where(np.isnan(v), np.int8(2), np.where(v == 1, np.int8(1), np.int8(0)))
            cols[c] = pa.DictionaryArray.from_arrays(pa.array(codes), flag_dict)
        elif s.dtype == object or pd.api.types.is_string_dtype(s.dtype):
            raw = pa.array(s, type=pa.string(), from_pandas=True)
            assert not (n and pc.any(pc.match_substring_regex(raw, r'[,"\n\r]')).as_py()), \
                f'{c}: text value contains a comma, quote, or line break'
            cols[c] = pc.fill_null(raw, 'NA')
        elif isinstance(s.dtype, np.dtype) and np.issubdtype(s.dtype, np.integer):
            cols[c] = pa.array(s.to_numpy(np.int64, copy=False))
        else:
            v = _as_float(s)
            na = np.isnan(v)
            is_int = c in int_set or c in null_int_set
            if not na.any():
                if is_int:
                    assert np.isfinite(v).all() and (v == np.round(v)).all(), f'{c}: not a whole number'
                    cols[c] = pa.array(v.astype(np.int64))
                else:
                    cols[c] = pa.array(v)
            elif na.all():
                assert c not in int_set, f'{c}: not a whole number'
                cols[c] = pa.DictionaryArray.from_arrays(na_codes, na_dict)
            elif is_int:
                assert c not in int_set, f'{c}: not a whole number'
                ok = ~na
                vo = v[ok]
                assert np.isfinite(vo).all() and (vo == np.round(vo)).all(), f'{c}: not a whole number'
                iv = np.zeros(n, dtype=np.int64)
                iv[ok] = vo.astype(np.int64)
                cols[c] = pc.fill_null(pc.cast(pa.array(iv, mask=na), pa.string()), 'NA')
            else:
                cols[c] = pc.fill_null(pc.cast(pa.array(v, type=pa.float64(), from_pandas=True), pa.string()), 'NA')
    table = pa.table(cols)
    header = (','.join(g.columns) + '\n').encode('utf-8')
    opts = pcsv.WriteOptions(include_header=False, batch_size=16384, quoting_style='none')
    with open(path, 'wb') as fh:
        fh.write(header)
        pcsv.write_csv(table, fh, write_options=opts)


# Columns the converter writes as 0 that the year file holds (made by the non-microdata imputations or the draw), and
# what makes each.
C_FROM_FILE = {
    **{c: 'blindness rule, non-microdata imputations' for c in ('blind1', 'blind2')},
    **{f'dep_ssn{k}': 'the drawn CPS status, dollars.py' for k in (1, 2, 3)},
    **{f'dep_ctc{k}': 'child credit eligibility, non-microdata imputations' for k in (1, 2, 3)},
    **{f'{p}_{b}': 'QBI rule, non-microdata imputations'
       for p in ('wagebill', 'sstb') for b in ('sole_prop', 'part', 'scorp', 'farm')},
    'kg_lt_basis': 'SOCA basis rule, non-microdata imputations', 'kg_lt_years_held': 'SOCA holding period rule',
    'q_death1': 'death probabilities, non-microdata imputations', 'q_death2': 'as q_death1',
    **{f'accruals.{a}': 'yearly unrealized gains, non-microdata imputations'
       for a in ('equities', 'pass_throughs', 'primary_home', 'other_home', 're_fund', 'dc', 'trusts')},
}


def column_table():
    """One row per column of the file: where it comes from in the rebuild's file, and whether Tax-Simulator reads it."""
    contract = {c[0]: c for c in C.CONTRACT}
    rows = []
    for c in FILE_COLUMNS:
        if c in KG_COLUMNS:
            status, source, what = KG_COLUMNS[c]
        elif c in contract:
            _, status, source, what = contract[c]
            if status == C.ZERO and c in C_FROM_FILE:
                status, source = 'same', f'{c} (made in the file: {C_FROM_FILE[c]})'
            elif status == C.ZERO:
                source = '0, as production writes it'
        else:
            status, source = EXTRA[c]
            what = ''
        if c in BASIS_FROM_FILE:
            status, source = 'same', (f'{c} (non-microdata imputations: value less the SCF\'s unrealized gain, the gain '
                                      'first held to the value; the calculator converter\'s formula does not hold it)')
        if c in RULES:
            source = RULES[c] + (f' [converter: {source}]' if c not in ('divorce_year', 'age1', 'male1') else '')
        rows.append({'column': c, 'status': status, 'from the rebuild': source, 'what it is': what,
                     'read by Tax-Simulator (R, main)': 'no' if c in NOT_READ_BY_R else 'yes'})
    # The national income columns follow production's 188, as the year file holds them.
    for c, what in NIF.COLUMNS.items():
        rows.append({'column': c, 'status': 'national income', 'from the rebuild': f'{c} (national_income/final.py)',
                     'what it is': what, 'read by Tax-Simulator (R, main)': 'no'})
    return pd.DataFrame(rows)


def _meta_nulls(meta, idx):
    """Total parquet null_count for column idx across row groups, or None if any row group lacks stats."""
    tot = 0
    for rg in range(meta.num_row_groups):
        st = meta.row_group(rg).column(idx).statistics
        if st is None or not st.has_null_count:
            return None
        tot += st.null_count
    return tot


def _read_live(path):
    """Reads only the columns build() needs, filters out weight <= 0 in Arrow before converting to pandas, and counts
    nulls on any unread column using parquet metadata (subtracting dropped rows when needed)."""
    pf = pq.ParquetFile(path)
    names = pf.schema_arrow.names
    need = C.needed_columns(names) | set(KG_FROM_FILE) | {
        'sex_spouse', 'blind2', 'q_death1', 'q_death2', 'n_dep_ctc', 'n_dep_eitc', 'alimony', 'alimony_exp',
        'kg_lt_years_held', 'kg_lt_basis', 'parent_rank', 'part_se', 'value.primary_mortgage', 'value.other_mortgage',
        'billionaire', 'billionaire_rank', 'forbes_uri', 'net_worth', 'synthetic_top', 'calc_agi',
        *CONSUMPTION, *BASIS_FROM_FILE, *(f'dep_{p}{k}' for p in ('ssn', 'ctc') for k in (1, 2, 3)),
        *NIF.COLUMNS,
    }
    tbl = pf.read(columns=[c for c in names if c in need])
    w = tbl['weight'].to_numpy(zero_copy_only=False).astype(float)
    assert not np.isnan(w).any(), f'missing weights: {int(np.isnan(w).sum())}'
    dropped = w <= 0
    drop_idx = np.flatnonzero(dropped)
    head = [f'records with a weight of 0 or less, left out (production writes live records only): {len(drop_idx):,}'
            + (f'; of them synthetic_top = 1: {int((tbl["synthetic_top"].to_numpy(zero_copy_only=False)[drop_idx] == 1).sum()):,}'
               if 'synthetic_top' in tbl.column_names else '')
            + (f'; their AGI (calc_agi) from ${tbl["calc_agi"].to_numpy(zero_copy_only=False)[drop_idx].min() / 1e6:,.1f} million to '
               f'${tbl["calc_agi"].to_numpy(zero_copy_only=False)[drop_idx].max() / 1e6:,.1f} million'
               if len(drop_idx) and 'calc_agi' in tbl.column_names else '')]
    f = (tbl.filter(pa.array(~dropped)) if len(drop_idx) else tbl).to_pandas()
    del tbl

    # Count missing values on the live records in columns build() does not read, so taxsim_file_notes.txt stays
    # complete without loading every column into pandas.
    meta, unread_nulls = pf.metadata, {}
    unread = [nm for nm in names if nm not in need]
    if unread:
        if meta.num_columns == len(names):
            stats = {nm: _meta_nulls(meta, idx) for idx, nm in enumerate(names) if nm not in need}
            known = {nm: n for nm, n in stats.items() if n}
            unknown = [nm for nm, n in stats.items() if n is None]
        else:
            known, unknown = {}, unread
        if not len(drop_idx):
            unread_nulls.update(known)
        if (len(drop_idx) and known) or unknown:
            extra = (list(known) if len(drop_idx) else []) + unknown
            tbl_u = pf.read(columns=extra)
            drop_pa, live_pa = (pa.array(drop_idx) if len(drop_idx) else None), (pa.array(~dropped) if unknown else None)
            for nm in known if len(drop_idx) else ():
                live_n = known[nm] - int(pc.sum(pc.is_null(pc.take(tbl_u[nm], drop_pa), nan_is_null=True)).as_py() or 0)
                if live_n > 0:
                    unread_nulls[nm] = live_n
            for nm in unknown:
                live_n = int(pc.sum(pc.is_null(pc.filter(tbl_u[nm], live_pa), nan_is_null=True)).as_py() or 0)
                if live_n > 0:
                    unread_nulls[nm] = live_n
            del tbl_u
    return f, head, unread_nulls, names


def main():
    # 1. Read the year file (needed columns only) and leave out the records with a weight of 0 or less.
    os.makedirs(OUT, exist_ok=True)
    common.say(f'taxsim file: input {INPUT}\noutput {OUT}')
    f, head, unread_nulls, col_order = _read_live(INPUT)
    # 2. Build the frame and check it. The year file's national income columns follow production's 188.
    g, notes = build(f, unread_nulls=unread_nulls, col_order=col_order)
    ni = [c for c in NIF.COLUMNS if c in f.columns]
    assert ni, f'{INPUT} has no national income columns'
    g = pd.concat([g, pd.DataFrame({c: f[c].to_numpy(float) for c in ni}, index=g.index)], axis=1)
    notes.append(f'national income columns after production\'s 188: {len(ni)} ({", ".join(ni)})')
    del f
    notes = head + notes
    notes += check(g)
    # 3. Write the column table, the file as CSV and Parquet, and the notes.
    table = column_table()
    table.to_csv(f'{OUT}/TAXSIM_FILE_COLUMNS.csv', index=False)
    common.say('columns by status: ' + ', '.join(f'{k} {v}' for k, v in table['status'].value_counts().items()))
    write_csv(g, f'{OUT}/tax_units_{Y}.csv')
    g.to_parquet(f'{OUT}/tax_units_{Y}.parquet', index=False)
    with open(f'{OUT}/taxsim_file_notes.txt', 'w') as fh:
        fh.write('\n'.join(notes) + '\n')
    common.say('notes:\n  ' + '\n  '.join(notes))
    common.say(f'written {OUT}/tax_units_{Y}.csv: {len(g):,} records, {g.shape[1]} columns')


if __name__ == '__main__':
    sys.exit(main())
