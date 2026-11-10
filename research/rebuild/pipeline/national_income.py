"""National income allocated to tax units: the minimum version.

This module adds to a finished year file one column for each component of national income, named ni_<component>,
and the tax columns that an effective tax rate needs. Each component is a published national total for the year
(the table resources/national_income/controls.csv) spread over the records by a rule that uses items the networks
drew. Every column sums over the file, with the file's weights, to its control total, and the components sum to
national income. The weights do not move.

The method follows Piketty, Saez and Zucman (PSZ) and Auten and Splinter (AS), with three additions. The Forbes
records get their business and corporate income from the yields that Balkir, Saez, Yagan and Zucman (BSYZ) measured,
and their dollars are taken off each control total before the rest is spread. Retained earnings and the corporate tax
also reach the owners of private C corporations, through business equity times a C corporation share. Where a choice
is open, the module writes one column for each way of making it: pass-through losses erased or kept, production
taxes spread by factor income or by consumption or left out (and taxes on products treated apart from the rest),
two C corporation shares, and six rules for the corporate tax. Each corporate tax column is also split into its
federal, state and local, and foreign parts, so that an effective tax rate on federal taxes can leave the other
parts out of both its numerator and its denominator.

Pre-tax national income then moves the pension and social insurance flows from workers to retirees, as in PSZ's
programs: contributions are taken out, benefits are put in, and the difference between them (the systems' primary
surplus) is spread so that the total does not change. A second total follows AS's concept: social insurance
benefits are left out, and private pensions follow AS's distribution approach.

The module runs on finished files with --run. It is not called by the reweighting step. The settings are the
section "national_income" of settings.json. The output columns are described in the run folder's README.md
(for the first runs, /nfs/roberts/scratch/pi_nrs36/jar335/rebuild/explore/2026-11-09/national_income/runs/README.md).
"""
import argparse
import os
import time

import numpy as np
import pandas as pd

from shared import common

S = common.SETTINGS['national_income']
RES = os.path.join(common.RESOURCES, 'national_income')
BN = 1e9
FOLDER_FILE = '{run}/{year}/tilt/y{year}/file_{year}.parquet'

# The control table's components, in the order they are built.
COMPONENTS = ['wages', 'employer_health', 'employer_pension', 'employer_other_insurance', 'employer_payroll_tax',
              'proprietors', 'scorp', 'rent_owner', 'rent_tenant', 'dividends_c', 'dividends_gov', 'retained_c',
              'corp_tax_federal', 'corp_tax_state', 'corp_tax_foreign', 'interest', 'production_tax_federal',
              'production_tax_state', 'subsidies', 'other']
CORP_TAX_ROWS = ['corp_tax_federal', 'corp_tax_state', 'corp_tax_foreign']
PRODUCTION_ROWS = ['production_tax_federal', 'production_tax_state', 'subsidies']   # subsidies are negative

# The two ways of treating reported pass-through losses (decision D1), and the ways of treating production taxes:
# the three of decision D3 (factor income, consumption, left out) and two that treat taxes on products apart
# (production_taxes).
LOSS_WAYS = ['erase', 'keep']
PRODUCTION_WAYS = ['factor', 'consumption', 'none', 'basic', 'mixed']

# The items read from the year file. Those in CARRIED are also written to the output, so that a report can group
# and rank the records without reading the year file again.
CARRIED = ['record_id', 'weight', 'billionaire', 'married', 'n_dep', 'age_range', 'age1', 'age2', 'filer', 'calc_agi',
           'net_worth', 'calc_liab_iit_net', 'calc_liab_pr', 'wages', 'capital_gains', 'dividends', 'txbl_int',
           'exempt_int', 'gross_ss', 'gross_pens_dist']
READ = CARRIED + ['wages1', 'wages2', 'trad_contr_er1', 'trad_contr_er2', 'elective1', 'elective2', 'se1', 'se2',
                  'part_se', 'sole_prop', 'farm', 'part_active', 'part_passive', 'part_active_loss', 'part_passive_loss',
                  'part_179', 'scorp_active', 'scorp_passive', 'scorp_active_loss', 'scorp_passive_loss', 'scorp_179',
                  'rent', 'rent_loss', 'farm_rent', 'div_ord', 'div_pref', 'kg_st', 'kg_lt', 'txbl_pens_dist',
                  'nontxbl_pens_dist', 'ui', 'value.dc', 'value.db', 'w_dc_stock_share', 'value.equities',
                  'value.trusts', 'value.pass_throughs', 'value.re_fund', 'value.other_home', 'value.primary_home',
                  'value.primary_mortgage', 'value.cash', 'value.bonds', 'value.life_ins', 'value.annuities',
                  'value.credit_cards', 'value.installment_debt', 'value.other_debt', 'value.credit_lines',
                  'total_consumption', 'other_gains', 'txbl_ira_dist', 'spouse_se_share']


def say(*parts):
    print(*parts, flush=True)


# ---- Tables ----

def control_totals(year):
    """The year's control totals in dollars: the components, which sum to national income, the published national
    income, the memo rows the rules read, and whether the year is published or projected. Stops if the components do
    not sum to the published total within the table's rounding.

    The memo rows are published only for 2015-2025. A projection year takes each memo row's 2025 ratio to its
    reference component (settings tables memo) times that component in the year."""
    t = pd.read_csv(os.path.join(RES, S['tables']['controls']))
    y = t[t['year'] == year]
    assert len(y), f'no control totals for {year} in {S["tables"]["controls"]}'
    comp = y[y['level'] == 'component'].set_index('component')['value_bn']
    missing = [c for c in COMPONENTS if c not in comp.index]
    extra = [c for c in comp.index if c not in COMPONENTS]
    assert not missing and not extra, f'control components missing {missing}, not known {extra}'
    published = float(y[(y['component'] == 'national_income')]['value_bn'].iloc[0]) * BN
    C = {c: float(comp[c]) * BN for c in COMPONENTS}
    gap = sum(C.values()) - published
    assert abs(gap) <= float(S['tables']['rounding_bn']) * BN * len(COMPONENTS), \
        f'{year}: the components sum to {sum(C.values()) / BN:.3f} bn against national income {published / BN:.3f} bn'
    memo = {}
    for name, reference in S['tables']['memo'].items():
        row = y[(y['component'] == name) & (y['level'] == 'memo')]
        if len(row):
            memo[name] = float(row['value_bn'].iloc[0]) * BN
        else:
            last = t[(t['level'] != 'total') & (t['kind'] == 'published')]['year'].max()
            z = t[t['year'] == last].set_index('component')['value_bn']
            memo[name] = float(z[name]) / float(z[reference]) * C[reference]
    kind = str(y['kind'].iloc[0])
    return C, published, memo, kind


def ownership_shares(year):
    """The shares of domestic corporate equity held by households, by retirement accounts and pension plans (life
    insurance included), and by nonprofits and government: the Financial Accounts by holder, with investment funds
    looked through to their holders (the table equity_ownership.csv, version look_through_domestic). A projection
    year has the last published year's shares."""
    t = pd.read_csv(os.path.join(RES, S['tables']['equity_ownership']))
    t = t[(t['year'] == year) & (t['version'] == 'look_through_domestic')].set_index('holder')['share']
    assert len(t), f'no equity ownership shares for {year}'
    out = {'retirement': float(t['retirement']), 'nonprofit': float(t['nonprofits']) + float(t['government'])}
    assert abs(float(t['households']) + sum(out.values()) - 1) < 1e-4, t
    # The table's shares are rounded; the household share is set so the three sum to exactly one.
    out['household'] = 1.0 - out['retirement'] - out['nonprofit']
    return out


def ccorp_share(df, w, version):
    """Each record's C corporation share of its business equity. The national version is one share for every
    record; the by_wealth version is the share of the record's net worth group, the groups being percentiles of tax
    units ranked by net worth."""
    t = pd.read_csv(os.path.join(RES, S['tables']['ccorp_share']))
    t = t[t['version'] == version]
    assert len(t), f'no C corporation share version {version}'
    if version == 'national':
        return np.full(len(df), float(t['ccorp_share'].iloc[0]))
    pct = weighted_percentile(item(df, 'net_worth'), w)
    out = np.full(len(df), np.nan)
    for _, r in t.iterrows():
        top = 100.0 + 1e-9 if r['net_worth_group_hi'] >= 100 else r['net_worth_group_hi']
        m = (pct >= r['net_worth_group_lo']) & (pct < top)
        out[m] = float(r['ccorp_share'])
    assert np.isfinite(out).all(), 'a record outside every net worth group'
    return out


def weighted_percentile(x, w):
    """Each record's percentile (0 to 100) in the weighted distribution of x: the share of the weight on records
    ranked below it, plus half its own."""
    o = np.argsort(x, kind='stable')
    cum = np.cumsum(w[o])
    p = np.empty(len(x))
    p[o] = 100.0 * (cum - 0.5 * w[o]) / cum[-1]
    return p


def wage_base(year, run):
    """The Social Security wage base of the year. Published bases are in the settings. A later year's base is the
    last published base grown as the average wage per worker grows in the files."""
    bases = {int(k): float(v) for k, v in S['payroll']['wage_base'].items()}
    if year in bases:
        return bases[year]
    last = max(bases)
    return bases[last] * average_wage(year, run) / average_wage(last, run)


def average_wage(year, run):
    """The average wage per worker in a year's file: wages over the weighted count of people with wages."""
    d = pd.read_parquet(FOLDER_FILE.format(run=run, year=year), columns=['weight', 'wages1', 'wages2'])
    w = d['weight'].to_numpy(float)
    pay = d[['wages1', 'wages2']].to_numpy(float)
    return float((w[:, None] * pay).sum() / (w[:, None] * (pay > 0)).sum())


# ---- Functions every component uses ----

def item(df, name):
    """A column of the file as numbers. A missing value stops the run."""
    x = df[name].to_numpy(float)
    bad = ~np.isfinite(x)
    assert not bad.any(), f'{name}: {int(bad.sum())} records with a missing value'
    return x


def spread(total, base, w, what):
    """total spread over the records in proportion to base: each record gets total x base / (sum of weight x base).
    The base must not be negative anywhere and must have a positive sum."""
    base = np.asarray(base, float)
    assert (base >= 0).all(), f'{what}: a negative allocation base'
    denominator = float((w * base).sum())
    assert denominator > 0, f'{what}: the allocation base sums to zero'
    return total * base / denominator


def share(base, w, what):
    """Each record's share of a base: base / (sum of weight x base). The weighted shares sum to 1."""
    return spread(1.0, base, w, what)


def positive(x):
    return np.maximum(np.asarray(x, float), 0.0)


# ---- Items of each record ----

def earners(df):
    """Each person's pay, two columns per record (the primary filer, the spouse). Social Security wages are W-2
    box 1 wages plus traditional elective deferrals, which box 1 leaves out. Employee pension contributions are all
    elective deferrals, traditional and Roth."""
    box1 = np.stack([item(df, 'wages1'), item(df, 'wages2')], 1)
    trad = np.stack([item(df, 'trad_contr_er1'), item(df, 'trad_contr_er2')], 1)
    elective = np.stack([item(df, 'elective1'), item(df, 'elective2')], 1)
    return {'fica': box1 + trad, 'elective': elective}


def self_employment_earnings(df):
    """Each person's net earnings from self-employment: 92.35% of the positive part of the person's Schedule C and F
    income (se1, se2) plus the person's part of partnership self-employment income. The partnership income is split
    between spouses by the spouse's share of the couple's self-employment earnings (spouse_se_share), as the
    calculator splits it."""
    f = float(S['payroll']['se_factor'])
    spouse = item(df, 'spouse_se_share')
    part = item(df, 'part_se')
    se1 = item(df, 'se1') + part * (1 - spouse)
    se2 = item(df, 'se2') + part * spouse
    return np.stack([f * positive(se1), f * positive(se2)], 1)


def partnership_net(df):
    """Net partnership income as it enters AGI: profits less losses less section 179 expensing."""
    return (item(df, 'part_active') + item(df, 'part_passive') - item(df, 'part_active_loss')
            - item(df, 'part_passive_loss') - item(df, 'part_179'))


def scorp_net(df):
    """Net S corporation income as it enters AGI: profits less losses less section 179 expensing."""
    return (item(df, 'scorp_active') + item(df, 'scorp_passive') - item(df, 'scorp_active_loss')
            - item(df, 'scorp_passive_loss') - item(df, 'scorp_179'))


def persons(df):
    """The number of people in the unit: the filer, a spouse, and the dependents."""
    return 1.0 + (item(df, 'married') == 1) + item(df, 'n_dep')


def retirement_shares(df, w, ctx):
    """Each record's share of the corporate equity and of the other assets held through pension plans and
    retirement accounts.

    1. Defined contribution accounts are the SCF's: IRAs and DC plans (value.dc) and account-type pensions
       (value.db), split into stock and the rest by the drawn stock share.
    2. Defined benefit claims are not in the file. Two stand-ins are built. PSZ's: 60% in proportion to taxable
       pensions, 30% to wages above the median wage, and 10% to non-taxable pensions. AS's: earned income as AS
       define it (as_db_proxy).
    3. A fixed share of pension-held assets (settings ownership db_share) is in defined benefit plans. The rest is in
       defined contribution accounts.
    Returns the shares of equity and of other assets with PSZ's stand-in ('equity', 'other'), the share of equity
    with AS's stand-in ('equity_as'), and the two stand-ins."""
    dc = positive(item(df, 'value.dc') + item(df, 'value.db'))
    stock = dc * item(df, 'w_dc_stock_share')
    wages = item(df, 'wages')
    median = float(common.wquantile(wages[wages > 0], w[wages > 0], [0.5])[0])
    db = (0.6 * share(item(df, 'txbl_pens_dist'), w, 'taxable pensions')
          + 0.3 * share(positive(wages - median), w, 'wages above the median')
          + 0.1 * share(item(df, 'nontxbl_pens_dist'), w, 'non-taxable pensions'))
    db_as = share(as_db_proxy(df, w, ctx), w, 'AS earned income')
    f = float(S['ownership']['db_share'])
    dc_stock = share(stock, w, 'retirement stock')
    return {'equity': (1 - f) * dc_stock + f * db,
            'other': (1 - f) * share(dc - stock, w, 'retirement assets other than stock') + f * db,
            'equity_as': (1 - f) * dc_stock + f * db_as,
            'db_proxy': db, 'db_proxy_as': db_as}


def as_db_proxy(df, w, ctx):
    """AS's stand-in for defined benefit claims (online appendix, pages 13-14): the unit's earned income, built in
    four steps. The dollar amounts are AS's, read as dollars of the year in settings (ownership as_db dollar_year)
    and moved in other years with the Social Security wage base.

    1. Earned income is wages up to $200,000, plus net earnings from self-employment, plus taxable pensions and IRA
       distributions up to $40,000.
    2. It is zero for a unit with no taxable pension or IRA distribution whose wages are below the 40th percentile
       of wages among units with wages.
    3. It is held to $300,000 for a married unit and to 70% of that for a single one.
    4. A tenth of non-taxable pension distributions above $10 million is added (AS's allowance for very generous
       plans and large accounts).
    Dependent filers get none, since AS leave them out."""
    A = S['ownership']['as_db']
    base_year = str(A['dollar_year'])
    k = ctx['wage_base'] / float(S['payroll']['wage_base'][base_year])
    wages = item(df, 'wages')
    se = self_employment_earnings(df).sum(1)
    retirement = item(df, 'txbl_pens_dist') + item(df, 'txbl_ira_dist')
    earned = (np.minimum(positive(wages), k * float(A['wage_cap'])) + se
              + np.minimum(positive(retirement), k * float(A['retirement_cap'])))
    dep = np.isin(item(df, 'age_range'), common.DEPENDENT_RANGES)
    has = (wages > 0) & ~dep
    floor = float(common.wquantile(wages[has], w[has], [float(A['wage_floor_quantile'])])[0])
    earned = np.where((retirement <= 0) & (wages < floor), 0.0, earned)
    cap = k * float(A['cap_married']) * np.where(item(df, 'married') == 1, 1.0, float(A['single_factor']))
    earned = np.minimum(earned, cap)
    earned = earned + float(A['rollover_share']) * positive(item(df, 'nontxbl_pens_dist')
                                                            - k * float(A['rollover_threshold']))
    return earned * ~dep


def nonprofit_share(df, w, pay):
    """AS's rule for income of nonprofits and government: half in proportion to the number of people, half to
    wages."""
    return 0.5 * share(persons(df), w, 'people') + 0.5 * share(pay, w, 'wages')


def household_equity(df, cc, forbes):
    """Corporate equity a household holds outside retirement accounts: stocks and stock funds, a fixed stock share
    of trusts, and the C corporation share of business equity. Forbes records are left out, as their corporate
    income is set by the overlay. Returns the public part and the private C corporation part."""
    ts = float(S['ownership']['trust_stock_share'])
    public = (positive(item(df, 'value.equities')) + ts * positive(item(df, 'value.trusts'))) * ~forbes
    private_c = cc * positive(item(df, 'value.pass_throughs')) * ~forbes
    return public, private_c


# ---- The Forbes overlay ----

def yield_ratios(df, w, C):
    """The economy's profit per dollar of holdings in the file: C corporation profits (dividends, retained earnings
    and corporate taxes) over stocks and stock funds, and pass-through profits (proprietors' and S corporation
    income) over business equity and real estate holdings."""
    stock = float((w * positive(item(df, 'value.equities'))).sum())
    private = float((w * positive(item(df, 'value.pass_throughs') + item(df, 'value.re_fund'))).sum())
    ccorp = C['dividends_c'] + C['retained_c'] + sum(C[r] for r in CORP_TAX_ROWS)
    return ccorp / stock, (C['proprietors'] + C['scorp']) / private


def forbes_yield_scale(year, df, w, C, run):
    """The factor on BSYZ's yields in a year other than theirs (settings forbes base_year): the economy's profit per
    dollar of holdings in the year over the same in the base year (yield_ratios), for public stock and for private
    holdings. BSYZ measure their yields year by year in the same way."""
    base = int(S['forbes']['base_year'])
    if year == base:
        return 1.0, 1.0
    d = pd.read_parquet(FOLDER_FILE.format(run=run, year=base), columns=['weight', 'value.equities',
                                                                          'value.pass_throughs', 'value.re_fund'])
    pub0, priv0 = yield_ratios(d, item(d, 'weight'), control_totals(base)[0])
    pub, priv = yield_ratios(df, w, C)
    return pub / pub0, priv / priv0


def forbes_overlay(df, cc, scale):
    """The business and corporate income of each Forbes record, from BSYZ's measured yields.

    1. Public corporations: pre-tax book profit is a yield times the record's public stock. The yield is BSYZ's in
       their year, times the year's factor (forbes_yield_scale) in other years.
    2. Private businesses (business equity and real estate holdings): the same kind of yield times the holdings,
       split into C corporations (the C corporation share) and pass-throughs (the rest).
    3. Corporate tax: the C corporation profits times BSYZ's worldwide tax rate (public and private rates differ).
       The worldwide tax is split into the part paid to the United States and the part paid abroad, by BSYZ's
       foreign shares.
    4. Dividends are the record's drawn dividends. Retained earnings are the profit left after the worldwide tax and
       the dividends, never below zero. Dividends, retained earnings and the worldwide tax add up to the profit.
    5. The pass-through profit goes to S corporations and to proprietors and partnerships in proportion to the
       record's positive reported income of each kind, or half to each where it reports neither.
    The national income columns count the worldwide tax, as BSYZ count it. BSYZ treat the foreign taxes that United
    States owners pay abroad as equal to the United States corporate tax that foreign owners pay, and the module
    gives all of the control to domestic owners in the same way.
    Returns the columns, each zero on records that are not on the list."""
    F = S['forbes']
    forbes = item(df, 'billionaire') == 1
    public = positive(item(df, 'value.equities')) * forbes
    private = positive(item(df, 'value.pass_throughs') + item(df, 'value.re_fund')) * forbes
    p_public = float(F['public_yield']) * scale[0] * public
    p_ccorp = float(F['private_yield']) * scale[1] * cc * private
    p_pass = float(F['private_yield']) * scale[1] * (1 - cc) * private
    t_pub, t_priv = float(F['tax_rate_public']), float(F['tax_rate_private'])
    abroad_pub, abroad_priv = float(F['foreign_tax_share_public']), float(F['foreign_tax_share_private'])
    world = t_pub * p_public + t_priv * p_ccorp
    abroad = t_pub * abroad_pub * p_public + t_priv * abroad_priv * p_ccorp
    dividends = item(df, 'dividends') * forbes
    retained = positive(p_public + p_ccorp - world - dividends)
    s_pos = positive(scorp_net(df))
    o_pos = positive(partnership_net(df)) + positive(item(df, 'sole_prop')) + positive(item(df, 'farm'))
    both = s_pos + o_pos
    to_scorp = np.where(both > 0, s_pos / np.where(both > 0, both, 1.0), float(F['scorp_share_if_none']))
    return {'forbes': forbes, 'corp_tax': world, 'corp_tax_us': world - abroad, 'corp_tax_abroad': abroad,
            'dividends_c': dividends, 'retained_c': retained,
            'scorp': p_pass * to_scorp, 'proprietors': p_pass * (1 - to_scorp),
            'public_profit': p_public, 'ccorp_profit': p_ccorp, 'pass_profit': p_pass}


# ---- Compensation of employees ----

def wages_component(df, w, C, ctx):
    """Wages and salaries: each person's Social Security wages times one factor that puts the total at the
    control. The gap (pay outside box 1 and the misreporting allowance) is then spread in proportion to wages."""
    fica = ctx['earners']['fica']
    k = C['wages'] / float((w[:, None] * fica).sum())
    ctx['wage_scale'] = k
    ctx['pay'] = k * fica
    ctx['notes'].append(f'wages: Social Security wages times {k:.4f}')
    return {'ni_wages': ctx['pay'].sum(1)}


def employer_health(df, w, C, ctx):
    """Employer health insurance: in proportion to each person's pay, held to a cap per person. The cap is a
    quantile of pay among people with pay (settings employer_health cap_quantile)."""
    pay = ctx['pay']
    has = pay > 0
    ww = np.broadcast_to(w[:, None], pay.shape)
    q = float(S['employer_health']['cap_quantile'])
    cap = float(common.wquantile(pay[has], ww[has], [q])[0])
    ctx['notes'].append(f'employer health: pay held to ${cap:,.0f} per person (quantile {q} of pay)')
    return {'ni_employer_health': spread(C['employer_health'], np.minimum(pay, cap).sum(1), w, 'employer health')}


def employer_pension(df, w, C, ctx):
    """Employer pension contributions (PSZ): in proportion to pay held to its 99th percentile, among people with
    a plan. A person has a plan if he or she makes elective deferrals, or if the household holds retirement
    accounts and the person has pay."""
    pay = ctx['pay']
    has = pay > 0
    ww = np.broadcast_to(w[:, None], pay.shape)
    cap = float(common.wquantile(pay[has], ww[has], [0.99])[0])
    accounts = (item(df, 'value.dc') + item(df, 'value.db')) > 0
    plan = (ctx['earners']['elective'] > 0) | (accounts[:, None] & has)
    base = (np.minimum(pay, cap) * plan).sum(1)
    ctx['notes'].append(f'employer pensions: pay held to ${cap:,.0f}; people with a plan '
                        f'{(ww * plan).sum() / 1e6:.1f} million of {(ww * has).sum() / 1e6:.1f} million with pay')
    return {'ni_employer_pension': spread(C['employer_pension'], base, w, 'employer pensions')}


def employer_other_insurance(df, w, C, ctx):
    """Employer contributions for life insurance, workers' compensation and the like: in proportion to pay
    (PSZ's rule for the residual supplements)."""
    return {'ni_employer_other_insurance': spread(C['employer_other_insurance'], ctx['pay'].sum(1), w,
                                                  'employer other insurance')}


def employer_payroll_tax(df, w, C, ctx):
    """Employer contributions for government social insurance.

    1. Unemployment insurance (a fixed share of the control, settings payroll ui_share): in proportion to pay held
       to its 90th percentile, PSZ's rule.
    2. The rest, the employer half of Social Security and Medicare: in proportion to each person's statutory
       employer tax (6.2% of Social Security wages up to the wage base, 1.45% of all of them).
    The Social Security and unemployment parts are kept, because pre-tax national income takes them out."""
    P = S['payroll']
    fica = ctx['earners']['fica']
    base = ctx['wage_base']
    oasdi = float(P['oasdi_rate']) / 2 * np.minimum(fica, base)
    hi = float(P['hi_rate']) / 2 * fica
    has = fica > 0
    ww = np.broadcast_to(w[:, None], fica.shape)
    ui_cap = float(common.wquantile(fica[has], ww[has], [0.9])[0])
    ui_total = float(P['ui_share']) * C['employer_payroll_tax']
    ui = spread(ui_total, np.minimum(fica, ui_cap).sum(1), w, 'unemployment insurance')
    statutory = (oasdi + hi).sum(1)
    rest = spread(C['employer_payroll_tax'] - ui_total, statutory, w, 'employer payroll tax')
    ctx['employer_oasdi'] = rest * np.divide(oasdi.sum(1), statutory, out=np.zeros(len(df)), where=statutory > 0)
    ctx['employer_ui'] = ui
    ctx['notes'].append(f'payroll: Social Security wage base ${base:,.0f}; unemployment insurance wages held to '
                        f'${ui_cap:,.0f}')
    return {'ni_employer_payroll_tax': ui + rest}


# ---- Business income ----

def losses_two_ways(parts, total, w, forbes, what):
    """A control total spread over reported business income in the two ways of decision D1.

    parts holds each business type's reported net income per record. Forbes records are left out.
    - erase (PSZ): the gap between the control and reported net income first erases the reported losses; what is
      left goes to the positive reported income in proportion. If the gap is too small to erase every loss, each
      loss is cut by the same fraction.
    - keep: reported income is kept as it is, losses included, and the gap goes to the positive reported income in
      proportion.
    Returns the two columns."""
    keep_in = ~forbes
    x = sum(parts.values()) * keep_in
    pos = sum(positive(v) for v in parts.values()) * keep_in
    neg = sum(positive(-v) for v in parts.values()) * keep_in
    P, L = float((w * pos).sum()), float((w * neg).sum())
    assert P > 0, f'{what}: no positive reported income'
    gap = total - (P - L)
    if gap >= L:
        erased = pos * total / P
    elif gap >= 0:
        erased = pos - neg * (L - gap) / L
    else:
        erased = x + gap * pos / P
    kept = x + gap * pos / P
    return erased, kept


def proprietors(df, w, C, ctx):
    """Proprietors' income with the inventory and depreciation adjustments: Schedule C, Schedule F and
    partnership income, each type's losses treated separately, in the two ways of decision D1. The Forbes records
    get the overlay's pass-through profit. The columns ending in _ccnat use the overlay built with the national C
    corporation share."""
    parts = {'sole_prop': item(df, 'sole_prop'), 'farm': item(df, 'farm'), 'partnership': partnership_net(df)}
    out = {}
    for suffix, fo in [('', ctx['forbes']), ('_ccnat', ctx['forbes_national'])]:
        total = C['proprietors'] - float((w * fo['proprietors']).sum())
        erased, kept = losses_two_ways(parts, total, w, fo['forbes'], 'proprietors')
        out[f'ni_proprietors_erase{suffix}'] = erased + fo['proprietors']
        out[f'ni_proprietors_keep{suffix}'] = kept + fo['proprietors']
    return out


def scorp(df, w, C, ctx):
    """S corporation profits (BEA's prototype accounts): S corporation income, in the two ways of decision D1. The
    Forbes records get the overlay's S corporation profit. The columns ending in _ccnat use the overlay built with the
    national C corporation share."""
    out = {}
    for suffix, fo in [('', ctx['forbes']), ('_ccnat', ctx['forbes_national'])]:
        total = C['scorp'] - float((w * fo['scorp']).sum())
        erased, kept = losses_two_ways({'scorp': scorp_net(df)}, total, w, fo['forbes'], 'S corporations')
        out[f'ni_scorp_erase{suffix}'] = erased + fo['scorp']
        out[f'ni_scorp_keep{suffix}'] = kept + fo['scorp']
    return out


# ---- Rental income ----

def rent_owner(df, w, C, ctx):
    """Rental income from owner-occupied housing: in proportion to the home's value less its mortgage, never below
    zero. Non-itemizers are covered the same way as itemizers."""
    equity = positive(item(df, 'value.primary_home') - item(df, 'value.primary_mortgage'))
    return {'ni_rent_owner': spread(C['rent_owner'], equity, w, 'home equity')}


def rent_tenant(df, w, C, ctx):
    """Other rental income of persons: reported rents and royalties (Schedule E and farm rents), in the two ways of
    decision D1, plus the gap to the control in proportion to the value of other homes and other real estate. The
    Forbes records keep their reported rents and are left out of the gap, which the overlay covers."""
    x = item(df, 'rent') - item(df, 'rent_loss') + item(df, 'farm_rent')
    value = positive(item(df, 'value.other_home') + item(df, 'value.re_fund')) * ~ctx['forbes']['forbes']
    out = {}
    for way, reported in [('erase', positive(x)), ('keep', x)]:
        gap = C['rent_tenant'] - float((w * reported).sum())
        out[f'ni_rent_tenant_{way}'] = reported + spread(gap, value, w, 'rental property')
    return out


# ---- Corporate income ----

def ownership_legs(total, household_base, forbes_amount, w, ctx, what):
    """A corporate amount split among owners by the Financial Accounts ownership shares of the year (AS's rule):
    retirement accounts, nonprofits and government, and households. The household part goes first to the Forbes
    records (the overlay's dollars) and the rest in proportion to household_base. Returns the column and its three
    parts."""
    O = ctx['ownership']
    retirement = O['retirement'] * total * ctx['retirement']['equity']
    nonprofit = O['nonprofit'] * total * ctx['nonprofit']
    household = O['household'] * total - float((w * forbes_amount).sum())
    assert household > 0, f'{what}: the Forbes records take more than the household part'
    house = spread(household, household_base, w, what) + forbes_amount
    return retirement + nonprofit + house, {'household': house, 'retirement': retirement, 'nonprofit': nonprofit}


def dividends_c(df, w, C, ctx):
    """Dividends of C corporations: split by the ownership shares; the household part in proportion to reported
    dividends, the Forbes records keeping their drawn dividends."""
    fo = ctx['forbes']
    col, _ = ownership_legs(C['dividends_c'], item(df, 'dividends') * ~fo['forbes'], fo['dividends_c'], w, ctx,
                            'dividends')
    return {'ni_dividends_c': col}


def retained_c(df, w, C, ctx):
    """Undistributed profits of C corporations (decision 5: credited to shareholders): split by the ownership
    shares; the household part in proportion to household corporate equity, public and private (decision 10).
    Written for both versions of the C corporation share; each version has its own Forbes overlay."""
    out = {}
    for name, cc, fo in [('', ctx['cc'], ctx['forbes']), ('_ccnat', ctx['cc_national'], ctx['forbes_national'])]:
        public, private_c = household_equity(df, cc, fo['forbes'])
        col, legs = ownership_legs(C['retained_c'], public + private_c, fo['retained_c'], w, ctx, 'retained earnings')
        out[f'ni_retained_c{name}'] = col
        if not name:
            for k, v in legs.items():
                out[f'ni_retained_c_{k}'] = v
    return out


def corp_tax_as(df, w, total, ctx, cc, fo, equity_rule, db_rule):
    """The corporate tax by AS's rule (decision 6).

    1. A quarter by wages.
    2. Three quarters by ownership of corporate capital, in four groups: household equity, household bonds (by
       taxable interest), retirement accounts, and nonprofits and government (half per person, half by wages). The
       groups take the year's equity ownership shares, with a fixed part of the household share (settings ownership
       corp_tax household_bond_share) moved to bonds.
    3. Retirement accounts: defined contribution accounts by their stock, and defined benefit claims by AS's earned
       income if db_rule is 'as', or by PSZ's stand-in if it is 'psz' (retirement_shares).
    4. Household equity: the Forbes records first get the overlay fo's worldwide tax. The rest is split between
       public stock and private C corporations in proportion to the two holdings. The public part follows AS's own
       proxies (three quarters by dividends, one quarter by realized gains on Schedule D and Form 4797) if
       equity_rule is 'proxies', or the holdings if it is 'holdings'. The private C corporation part follows the C
       corporation share cc of business equity."""
    O, T = ctx['ownership'], S['ownership']['corp_tax']
    capital = (1 - float(T['wage_share'])) * total
    bonds = float(T['household_bond_share']) * O['household']
    retirement = ctx['retirement']['equity_as' if db_rule == 'as' else 'equity']
    out = spread(float(T['wage_share']) * total, ctx['pay'].sum(1), w, 'corporate tax: wages')
    out = out + O['retirement'] * capital * retirement
    out = out + O['nonprofit'] * capital * ctx['nonprofit']
    out = out + spread(bonds * capital, item(df, 'txbl_int'), w, 'corporate tax: bonds')
    equity = (O['household'] - bonds) * capital - float((w * fo['corp_tax']).sum())
    assert equity > 0, 'corporate tax: the Forbes records take more than the household equity part'
    public, private_c = household_equity(df, cc, fo['forbes'])
    hp, hc = float((w * public).sum()), float((w * private_c).sum())
    if equity_rule == 'proxies':
        free = ~fo['forbes']
        gains = positive(item(df, 'capital_gains') + item(df, 'other_gains')) * free
        public_base = 0.75 * share(item(df, 'dividends') * free, w, 'dividends') + 0.25 * share(gains, w, 'gains')
    else:
        public_base = public
    out = out + spread(equity * hp / (hp + hc), public_base, w, 'corporate tax: public equity')
    out = out + spread(equity * hc / (hp + hc), private_c, w, 'corporate tax: private C corporations')
    return out + fo['corp_tax']


def corp_tax_tsg(df, w, total, foreign_share):
    """The corporate tax by tax-simulator-gpu's convention for its distribution tables (years/corporate/burden_jax.py,
    the capital_income spread, with config economy corp.yaml and distribution.yaml).

    1. Labor income is wages plus 80% of business income; capital income is interest, dividends and realized gains
       plus 20% of business income. Business income is Schedule C and F income plus the positive part of net
       partnership and S corporation income. Both are held at zero or above.
    2. Dependent filers get none of the tax: tax-simulator-gpu totals the bases over the units its distribution
       tables count, which leave out returns filed by dependents (reporting/corporate_spread.py).
    3. A share of the tax (the normal-return share, 0.375) falls on the normal return and splits half to labor
       income, half to capital income. The rest falls on above-normal returns, over capital income.
    4. The foreign share (0.40) of the two capital parts is dropped. With it the column sums to less than the
       control; it is written for the numerator comparison only.
    The Forbes overlay is not applied, so the column is the convention as tax-simulator-gpu applies it."""
    T = S['corp_tax_tsg']
    s = float(T['normal_return_share'])
    counted = ~np.isin(item(df, 'age_range'), common.DEPENDENT_RANGES)
    business = item(df, 'sole_prop') + item(df, 'farm') + positive(partnership_net(df) + scorp_net(df))
    financial = sum(item(df, c) for c in ['txbl_int', 'exempt_int', 'div_ord', 'div_pref', 'kg_st', 'kg_lt'])
    labor = positive(item(df, 'wages') + (1 - float(T['pass_through_capital_share'])) * business) * counted
    capital = positive(float(T['pass_through_capital_share']) * business + financial) * counted
    above = spread((1 - s) * total * (1 - foreign_share), capital, w, 'tsg above-normal')
    on_labor = spread(s * total * 0.5, labor, w, 'tsg labor')
    on_capital = spread(s * total * 0.5 * (1 - foreign_share), capital, w, 'tsg normal capital')
    return above + on_labor + on_capital


def corp_tax_by_government(col, w, C, fo):
    """Each record's corporate tax column split into the federal, the state and local, and the foreign part.

    1. The Forbes records' overlay tax (when fo is given): the part paid to the United States is split between
       federal and state and local governments in proportion to the two control rows; the part paid abroad is
       foreign.
    2. The rest of the column (the general rules, on every record) takes what is left of each control row, in
       proportion to the three remainders. Without an overlay, each record's column is split in proportion to the
       three control rows.
    The federal parts sum to the federal control row (or, for the column that drops tax-simulator-gpu's foreign
    share, to the same fraction of it)."""
    rows = {'federal': C['corp_tax_federal'], 'state': C['corp_tax_state'], 'foreign': C['corp_tax_foreign']}
    total = sum(rows.values())
    if fo is None:
        return {g: col * v / total for g, v in rows.items()}
    us = fo['corp_tax_us']
    domestic = rows['federal'] + rows['state']
    own = {'federal': us * rows['federal'] / domestic, 'state': us * rows['state'] / domestic,
           'foreign': fo['corp_tax_abroad']}
    rest = col - fo['corp_tax']
    left = {g: rows[g] - float((w * own[g]).sum()) for g in rows}
    assert min(left.values()) >= 0, f'corporate tax: the Forbes records take more than a control row ({left})'
    rest_total = sum(left.values())
    return {g: rest * left[g] / rest_total + own[g] for g in rows}


def corp_tax(df, w, C, ctx):
    """The corporate tax, all three rows of the control (federal, state and local, foreign), in six versions, each
    with its federal, state and local, and foreign parts (corp_tax_by_government).

    - ni_corp_tax: AS's rule with AS's own proxies (defined benefit claims by AS's earned income, public equity by
      dividends and gains), private C corporations by the C corporation share by net worth group.
    - _ccnat: the same with the national C corporation share and its Forbes overlay.
    - _holdings: the same with public equity by holdings.
    - _pszdb: the same with defined benefit claims by PSZ's stand-in.
    - _tsg and _tsg_foreign: tax-simulator-gpu's convention without and with its foreign share."""
    total = sum(C[r] for r in CORP_TAX_ROWS)
    T = S['corp_tax_tsg']
    fo, fn = ctx['forbes'], ctx['forbes_national']
    cols = {'ni_corp_tax': (corp_tax_as(df, w, total, ctx, ctx['cc'], fo, 'proxies', 'as'), fo),
            'ni_corp_tax_ccnat': (corp_tax_as(df, w, total, ctx, ctx['cc_national'], fn, 'proxies', 'as'), fn),
            'ni_corp_tax_holdings': (corp_tax_as(df, w, total, ctx, ctx['cc'], fo, 'holdings', 'as'), fo),
            'ni_corp_tax_pszdb': (corp_tax_as(df, w, total, ctx, ctx['cc'], fo, 'proxies', 'psz'), fo),
            'ni_corp_tax_tsg': (corp_tax_tsg(df, w, total, 0.0), None),
            'ni_corp_tax_tsg_foreign': (corp_tax_tsg(df, w, total, float(T['foreign_share'])), None)}
    out = {}
    for k, (v, overlay) in cols.items():
        out[k] = v
        for g, part in corp_tax_by_government(v, w, C, overlay).items():
            out[f'tax_corp_{g}' + k[len('ni_corp_tax'):]] = part
    return out


# ---- Interest ----

MARKET = ['ni_wages', 'ni_employer_health', 'ni_employer_pension', 'ni_employer_other_insurance',
          'ni_employer_payroll_tax', 'ni_proprietors_erase', 'ni_scorp_erase', 'ni_rent_owner', 'ni_rent_tenant_erase',
          'ni_dividends_c', 'ni_retained_c', 'ni_corp_tax']


def market_income(cols, interest=True):
    """The record's factor income from the components built before government dividends, other income and
    production taxes, with losses erased and the headline corporate rules. It is the base of the items that
    follow."""
    return sum(cols[n] for n in MARKET + (['ni_interest'] if interest else []))


def posttax_proxy(df, factor):
    """A stand-in for post-tax income, the base PSZ use for government interest and for the primary surplus of
    Social Security: factor income built so far, plus Social Security, unemployment and pension benefits, less the
    federal income tax and payroll taxes the calculator computed, never below zero."""
    return positive(factor + item(df, 'gross_ss') + item(df, 'ui') + item(df, 'gross_pens_dist')
                    - item(df, 'calc_liab_iit_net') - item(df, 'calc_liab_pr'))


def interest(df, w, C, ctx, cols):
    """Net interest, built as PSZ build it: the interest persons receive, less the interest government pays, less
    the interest persons pay on debts other than mortgages.

    1. Interest received (NIPA personal interest income, a memo row): the part imputed to pension plans in
       proportion to retirement assets other than stock; the part imputed to life insurance in proportion to life
       insurance and annuities; the rest goes first to reported interest (taxable and tax-exempt) as reported, then
       in proportion to deposits and bonds.
    2. Government interest (a memo row) is taken out in proportion to the post-tax income stand-in (PSZ's rule).
    3. Interest persons pay (a memo row) is taken out in proportion to consumer debts: credit cards, installment
       loans, lines of credit and other debts.
    4. What is left between the three memo rows and the control (miscellaneous payments) is spread with the
       interest received."""
    M = ctx['memo']
    receipts_total = C['interest'] + M['gov_interest_net_paid'] + M['personal_interest_payments']
    scale = receipts_total / M['personal_interest_income']
    pension = scale * M['interest_imputed_pension_plans'] * ctx['retirement']['other']
    life = spread(scale * M['interest_imputed_life_insurance'],
                  positive(item(df, 'value.life_ins') + item(df, 'value.annuities')), w, 'life insurance')
    household = scale * (M['personal_interest_income'] - M['interest_imputed_pension_plans']
                         - M['interest_imputed_life_insurance'])
    reported = item(df, 'txbl_int') + item(df, 'exempt_int')
    rep = float((w * reported).sum())
    if rep >= household:
        house = reported * household / rep
    else:
        house = reported + spread(household - rep, positive(item(df, 'value.cash') + item(df, 'value.bonds')), w,
                                  'deposits and bonds')
    debts = positive(sum(item(df, c) for c in ['value.credit_cards', 'value.installment_debt', 'value.other_debt',
                                                   'value.credit_lines']))
    paid = spread(M['personal_interest_payments'], debts, w, 'consumer debts')
    factor = market_income(cols, interest=False) + pension + life + house - paid
    gov = spread(M['gov_interest_net_paid'], posttax_proxy(df, factor), w, 'post-tax income')
    ctx['notes'].append(f'interest: received {receipts_total / BN:,.1f} bn (pension plans {scale * M["interest_imputed_pension_plans"] / BN:,.1f}, '
                        f'life insurance {scale * M["interest_imputed_life_insurance"] / BN:,.1f}, reported {rep / BN:,.1f}); '
                        f'government interest {M["gov_interest_net_paid"] / BN:,.1f} bn and consumer interest '
                        f'{M["personal_interest_payments"] / BN:,.1f} bn taken out')
    return {'ni_interest': pension + life + house - paid - gov}


# ---- Government dividends, other income and production taxes ----



def other_items(df, w, C, ctx, cols):
    """Net dividends received by government, and business transfers plus the surplus of government enterprises: in
    proportion to the record's positive factor income so far."""
    base = positive(market_income(cols))
    return {'ni_dividends_gov': spread(C['dividends_gov'], base, w, 'government dividends'),
            'ni_other': spread(C['other'], base, w, 'other income')}


def products_taxes(year, C):
    """The taxes on products and imports (sales taxes, excise taxes, customs duties) inside each government's
    control row of production taxes, in dollars (the table production_products.csv). A year the table does not
    cover takes the last covered year's ratio of each item to its control row."""
    t = pd.read_csv(os.path.join(RES, S['tables']['products']))
    have = t[t['year'] == year].set_index('item')['value_bn']
    if not len(have):
        last = int(t['year'].max())
        then = t[t['year'] == last].set_index('item')['value_bn']
        C_last = control_totals(last)[0]
        return {g: float(then[f'products_{g}']) * BN / C_last[f'production_tax_{g}'] * C[f'production_tax_{g}']
                for g in ['federal', 'state']}
    return {g: float(have[f'products_{g}']) * BN for g in ['federal', 'state']}


def production_taxes(df, w, C, ctx, cols):
    """Taxes on production and imports less subsidies, federal and state, in the ways of decision D3 and two more
    that treat taxes on products (sales taxes, excise taxes, customs duties) apart from the other taxes on
    production (property taxes, licenses) and subsidies.

    - factor (PSZ): all of them in proportion to factor income at factor cost, with losses erased, never below zero.
    - consumption: all of them in proportion to the record's consumption (the CEX items drawn on every record).
    - none: left out (a total without them).
    - basic (BSYZ's basic prices): taxes on products left out; the other taxes on production less subsidies in
      proportion to factor income.
    - mixed (AS's split): taxes on products in proportion to consumption; the other taxes on production less
      subsidies in proportion to factor income.
    The income columns are net of subsidies. The tax columns are taxes before subsidies, with the same record shares:
    all governments (tax_production_<way>) and federal only (tax_production_federal_<way>)."""
    s_factor = share(positive(market_income(cols) + cols['ni_dividends_gov'] + cols['ni_other']), w,
                     'production taxes by factor income')
    s_cons = share(item(df, 'total_consumption'), w, 'production taxes by consumption')
    P = ctx['products']
    tax = {g: C[f'production_tax_{g}'] for g in ['federal', 'state']}
    other = {g: tax[g] - P[g] for g in tax}
    sub = C['subsidies']
    net = sum(C[r] for r in PRODUCTION_ROWS)
    # Each way: (income column, all-government taxes, federal taxes), each the sum of (amount, record shares) pieces.
    ways = {'factor': ([(net, s_factor)], [(tax['federal'] + tax['state'], s_factor)], [(tax['federal'], s_factor)]),
            'consumption': ([(net, s_cons)], [(tax['federal'] + tax['state'], s_cons)], [(tax['federal'], s_cons)]),
            'basic': ([(other['federal'] + other['state'] + sub, s_factor)],
                      [(other['federal'] + other['state'], s_factor)], [(other['federal'], s_factor)]),
            'mixed': ([(P['federal'] + P['state'], s_cons), (other['federal'] + other['state'] + sub, s_factor)],
                      [(P['federal'] + P['state'], s_cons), (other['federal'] + other['state'], s_factor)],
                      [(P['federal'], s_cons), (other['federal'], s_factor)])}
    out = {}
    for way, (income, all_gov, federal) in ways.items():
        out[f'ni_production_tax_{way}'] = sum(a * x for a, x in income)
        out[f'tax_production_{way}'] = sum(a * x for a, x in all_gov)
        out[f'tax_production_federal_{way}'] = sum(a * x for a, x in federal)
    ctx['notes'].append(f'production taxes: taxes on products {(P["federal"] + P["state"]) / BN:,.1f} bn (federal '
                        f'{P["federal"] / BN:,.1f}), other taxes on production {(other["federal"] + other["state"]) / BN:,.1f} bn, '
                        f'subsidies {sub / BN:,.1f} bn')
    return out


# ---- Pensions and social insurance (pre-tax national income) ----

def pension_bases(df, w):
    """The record-level amounts that the pension and social insurance totals are spread over: employee pension
    contributions (all elective deferrals), private pension benefits (taxable pensions plus non-taxable pensions at
    a weight that makes them one sixth of taxable pensions in total, PSZ's weight; IRA distributions are not
    benefits), Social Security benefits and unemployment benefits. Returns the amounts and the weight."""
    taxable, nontax = item(df, 'txbl_pens_dist'), item(df, 'nontxbl_pens_dist')
    lam = float(S['pensions']['nontaxable_weight']) * float((w * taxable).sum()) / float((w * nontax).sum())
    return {'pension_contrib_household': item(df, 'elective1') + item(df, 'elective2'),
            'pension_benefits': taxable + lam * nontax,
            'si_benefits_ss': item(df, 'gross_ss'), 'si_benefits_ui': item(df, 'ui')}, lam


def pension_totals(year, C, bases, w, run):
    """The national totals of the pension and social insurance flows (pensions_nipa.csv). A year the table does not
    cover takes the last covered year's ratio: for contributions, the ratio to a control component (settings
    pensions projection); for benefits ("file"), the ratio of the national total to the file's own total of the
    same benefit, applied to this year's file."""
    t = pd.read_csv(os.path.join(RES, S['tables']['pensions']))
    have = t[t['year'] == year].set_index('item')['value_bn']
    rules = S['pensions']['projection']
    if len(have):
        return {k: float(have[k]) * BN for k in rules}
    last = int(t['year'].max())
    then = t[t['year'] == last].set_index('item')['value_bn'] * BN
    out = {}
    C_last = None
    for k, rule in rules.items():
        if rule == 'file':
            d = pd.read_parquet(FOLDER_FILE.format(run=run, year=last), columns=READ)
            wl = item(d, 'weight')
            b_last, _ = pension_bases(d, wl)
            out[k] = float(then[k]) / float((wl * b_last[k]).sum()) * float((w * bases[k]).sum())
        else:
            if C_last is None:
                C_last = control_totals(last)[0]
            out[k] = float(then[k]) / C_last[rule] * C[rule]
    return out


def pension_identity(df, w, C, ctx, cols):
    """The pension and social insurance flows that turn factor income into pre-tax national income, after PSZ's
    programs (build_usdina.do, the section on personal pre-tax income and the primary surplus). PSZ scale each flow
    to its national total, and so does this function (pension_totals).

    1. Private pensions. Contributions out: the employer's (the employer pension column) and the households' (the
       national total in proportion to elective deferrals). Benefits in: the national total of benefits in
       proportion to the private pension amount of pension_bases.
    2. Social insurance. Contributions out: Social Security and unemployment insurance, the employer's (the parts
       kept from the employer payroll tax column), the employee's (6.2% of Social Security wages up to the wage base)
       and the self-employed's (12.4% of net earnings up to the room left under the base), all scaled by one factor
       to the national total. Medicare's hospital insurance tax stays in income, as in PSZ. Benefits in: Social
       Security and unemployment benefits as drawn, each scaled to its national total.
    3. The primary surplus of each system (contributions less benefits) is spread so that each system's three columns
       sum to zero: the private one in proportion to compensation of employees, the social insurance one in
       proportion to the post-tax income stand-in (posttax_proxy), PSZ's rules.
    4. AS's version of the private pensions, for the AS-concept total (AS's distribution approach): the same
       contributions out; benefits in as the taxable pensions and IRA distributions on the returns, not scaled; and
       the rest of the contributions (the excess of contributions over those benefits) in proportion to the
       records' shares of retirement-held equity, with AS's stand-in for defined benefit claims.
    Returns the columns and the Social Security contributions taken out (for decision D2)."""
    bases, lam = pension_bases(df, w)
    T = pension_totals(ctx['year'], C, bases, w, ctx['run'])
    contrib_p = cols['ni_employer_pension'] + spread(T['pension_contrib_household'],
                                                     bases['pension_contrib_household'], w, 'deferrals')
    benefit_p = spread(T['pension_benefits'], bases['pension_benefits'], w, 'pension benefits')
    comp = sum(cols[n] for n in ['ni_wages', 'ni_employer_health', 'ni_employer_pension',
                                 'ni_employer_other_insurance', 'ni_employer_payroll_tax'])
    surplus_p = spread(float((w * contrib_p).sum()) - float((w * benefit_p).sum()), comp, w, 'compensation')

    P = S['payroll']
    fica, base = ctx['earners']['fica'], ctx['wage_base']
    employee = float(P['oasdi_rate']) / 2 * np.minimum(fica, base)
    se = self_employment_earnings(df)
    self_emp = float(P['oasdi_rate']) * np.minimum(se, positive(base - fica))
    oasdi = ctx['employer_oasdi'] + employee.sum(1) + self_emp.sum(1)
    raw = oasdi + ctx['employer_ui']
    factor = T['si_contrib'] / float((w * raw).sum())
    contrib_s = factor * raw
    benefit_s = (spread(T['si_benefits_ss'], bases['si_benefits_ss'], w, 'Social Security')
                 + spread(T['si_benefits_ui'], bases['si_benefits_ui'], w, 'unemployment benefits'))
    posttax = posttax_proxy(df, market_income(cols) + cols['ni_dividends_gov'] + cols['ni_other'])
    surplus_s = spread(float((w * contrib_s).sum()) - float((w * benefit_s).sum()), posttax, w, 'post-tax income')
    ctx['notes'].append(f'pensions: non-taxable pensions weighted {lam:.3f}; private contributions '
                        f'{float((w * contrib_p).sum()) / BN:,.1f} bn, benefits {T["pension_benefits"] / BN:,.1f} bn; '
                        f'social insurance contributions {T["si_contrib"] / BN:,.1f} bn (the computed ones times '
                        f'{factor:.3f}), benefits {float((w * benefit_s).sum()) / BN:,.1f} bn (Social Security times '
                        f'{T["si_benefits_ss"] / float((w * bases["si_benefits_ss"]).sum()):.3f})')
    benefit_as = positive(item(df, 'txbl_pens_dist') + item(df, 'txbl_ira_dist'))
    surplus_as = (float((w * contrib_p).sum()) - float((w * benefit_as).sum())) * ctx['retirement']['equity_as']
    return {'ni_pension_contrib': -contrib_p, 'ni_pension_benefits': benefit_p, 'ni_pension_surplus': surplus_p,
            'ni_si_contrib': -contrib_s, 'ni_si_benefits': benefit_s, 'ni_si_surplus': surplus_s,
            'ni_payroll_addback': factor * oasdi,
            'ni_pension_benefits_as': benefit_as, 'ni_pension_surplus_as': surplus_as}


# ---- Totals and realized gains ----

FACTOR_COMMON = ['ni_wages', 'ni_employer_health', 'ni_employer_pension', 'ni_employer_other_insurance',
                 'ni_employer_payroll_tax', 'ni_rent_owner', 'ni_dividends_c', 'ni_dividends_gov', 'ni_retained_c',
                 'ni_corp_tax', 'ni_interest', 'ni_other']
IDENTITY = ['ni_pension_contrib', 'ni_pension_benefits', 'ni_pension_surplus', 'ni_si_contrib', 'ni_si_benefits',
            'ni_si_surplus']


IDENTITY_AS = ['ni_pension_contrib', 'ni_pension_benefits_as', 'ni_pension_surplus_as']


def parts_of(loss, production):
    """The columns that add up to pre-tax national income, before the pension and social insurance flows, for one
    way of treating losses and production taxes."""
    parts = FACTOR_COMMON + [f'ni_proprietors_{loss}', f'ni_scorp_{loss}', f'ni_rent_tenant_{loss}']
    if production != 'none':
        parts.append(f'ni_production_tax_{production}')
    return parts


def totals(cols):
    """The totals.

    1. Factor national income (production taxes by factor income) for each loss treatment.
    2. Pre-tax national income for each loss and production tax treatment. ni_pretax is losses erased and
       production taxes by factor income, the PSZ treatment.
    3. The AS-concept total (ni_pretax_as): losses kept, production taxes the mixed way, social insurance left as
       factor income (contributions stay in, benefits are not added, as AS leave transfers out of pre-tax income),
       and private pensions by AS's distribution approach.
    4. The change in the business and retained earnings columns from using the national C corporation share in
       place of the shares by net worth group, for each loss treatment (ni_ccnat_shift_<loss>). Pre-tax national
       income with the national share is the total less ni_corp_tax, plus ni_corp_tax_ccnat and the change."""
    identity = sum(cols[n] for n in IDENTITY)
    out = {}
    for loss in LOSS_WAYS:
        out[f'ni_factor_{loss}'] = sum(cols[n] for n in parts_of(loss, 'factor'))
        for prod in PRODUCTION_WAYS:
            out[f'ni_pretax_{loss}_{prod}'] = sum(cols[n] for n in parts_of(loss, prod)) + identity
        out[f'ni_ccnat_shift_{loss}'] = sum(cols[f'{n}_ccnat'] - cols[n] for n in
                                            [f'ni_proprietors_{loss}', f'ni_scorp_{loss}', 'ni_retained_c'])
    out['ni_pretax'] = out['ni_pretax_erase_factor']
    out['ni_pretax_as'] = sum(cols[n] for n in parts_of('keep', 'mixed') + IDENTITY_AS)
    return out


def realized_gains(df, w, national_income):
    """Realized gains for the effective tax rate's denominator (decision D5), from the positive part of Schedule D
    gains: Saez and Zucman's gains above 3% of national income (each record's gains cut by one factor), and BSYZ's
    half of gains."""
    G = S['gains']
    kg = positive(item(df, 'capital_gains'))
    total = float((w * kg).sum())
    factor = max(0.0, 1 - float(G['sz_share_of_national_income']) * national_income / total)
    return {'ni_gains_sz': factor * kg, 'ni_gains_half': float(G['bsyz_share']) * kg}


# ---- Checks ----

def checks(cols, w, C, published, year, products_tax):
    """The stops: each component column equals its control to the dollar; the totals equal national income; and
    every total equals the sum of its parts on every record. Returns a table of the comparisons."""
    tol = float(S['checks']['dollars'])
    rows = []

    def compare(column, target, what):
        got = float((w * cols[column]).sum())
        rows.append({'year': year, 'column': column, 'control': what, 'control_bn': target / BN, 'file_bn': got / BN,
                     'difference_dollars': got - target})

    single = {'wages': 'ni_wages', 'employer_health': 'ni_employer_health', 'employer_pension': 'ni_employer_pension',
              'employer_other_insurance': 'ni_employer_other_insurance',
              'employer_payroll_tax': 'ni_employer_payroll_tax', 'rent_owner': 'ni_rent_owner',
              'dividends_c': 'ni_dividends_c', 'dividends_gov': 'ni_dividends_gov', 'interest': 'ni_interest',
              'other': 'ni_other', 'retained_c': 'ni_retained_c'}
    for comp, column in single.items():
        compare(column, C[comp], comp)
    compare('ni_retained_c_ccnat', C['retained_c'], 'retained_c')
    for loss in LOSS_WAYS:
        for comp in ['proprietors', 'scorp']:
            compare(f'ni_{comp}_{loss}', C[comp], comp)
            compare(f'ni_{comp}_{loss}_ccnat', C[comp], comp)
        compare(f'ni_rent_tenant_{loss}', C['rent_tenant'], 'rent_tenant')
        compare(f'ni_ccnat_shift_{loss}', 0.0, 'zero')
    corp = sum(C[r] for r in CORP_TAX_ROWS)
    for v in ['', '_ccnat', '_holdings', '_pszdb', '_tsg']:
        compare(f'ni_corp_tax{v}', corp, 'corp_tax (three rows)')
        for g in ['federal', 'state', 'foreign']:
            compare(f'tax_corp_{g}{v}', C[f'corp_tax_{g}'], f'corp_tax_{g}')
    prod = sum(C[r] for r in PRODUCTION_ROWS)
    products = sum(products_tax.values())
    for way in ['factor', 'consumption', 'mixed']:
        compare(f'ni_production_tax_{way}', prod, 'production_tax (two rows) plus subsidies')
        compare(f'tax_production_federal_{way}', C['production_tax_federal'], 'production_tax_federal')
    compare('ni_production_tax_basic', prod - products, 'production_tax less taxes on products, plus subsidies')
    compare('tax_production_federal_basic', C['production_tax_federal'] - products_tax['federal'],
            'production_tax_federal less federal taxes on products')
    national = sum(C.values())
    left_out = {'none': prod, 'basic': products}
    for loss in LOSS_WAYS:
        compare(f'ni_factor_{loss}', national, 'national income (sum of components)')
        for p in PRODUCTION_WAYS:
            compare(f'ni_pretax_{loss}_{p}', national - left_out.get(p, 0.0),
                    'national income' + {'none': ' less production taxes and subsidies',
                                         'basic': ' less taxes on products'}.get(p, ''))
    compare('ni_pretax_as', national, 'national income')
    rows_table = pd.DataFrame(rows)
    rows_table['ok'] = rows_table['difference_dollars'].abs() <= tol
    identity = {n: float((w * cols[n]).sum()) for n in IDENTITY + IDENTITY_AS}
    pens = identity['ni_pension_contrib'] + identity['ni_pension_benefits'] + identity['ni_pension_surplus']
    soc = identity['ni_si_contrib'] + identity['ni_si_benefits'] + identity['ni_si_surplus']
    pens_as = sum(identity[n] for n in IDENTITY_AS)
    extra = pd.DataFrame([{'year': year, 'column': 'pension columns', 'control': 'zero', 'control_bn': 0.0,
                           'file_bn': pens / BN, 'difference_dollars': pens, 'ok': abs(pens) <= tol},
                          {'year': year, 'column': 'social insurance columns', 'control': 'zero', 'control_bn': 0.0,
                           'file_bn': soc / BN, 'difference_dollars': soc, 'ok': abs(soc) <= tol},
                          {'year': year, 'column': 'pension columns, AS version', 'control': 'zero',
                           'control_bn': 0.0, 'file_bn': pens_as / BN, 'difference_dollars': pens_as,
                           'ok': abs(pens_as) <= tol},
                          {'year': year, 'column': 'components', 'control': 'published national income',
                           'control_bn': published / BN, 'file_bn': national / BN,
                           'difference_dollars': national - published, 'ok': True}])
    table = pd.concat([rows_table, extra], ignore_index=True)
    # Every total equals the sum of its parts on every record. The parts are added again here in another order,
    # so the two sums may differ by rounding: by at most a billionth of the sum of the parts' sizes.
    for loss in LOSS_WAYS:
        for p in PRODUCTION_WAYS:
            parts = np.stack([cols[n] for n in parts_of(loss, p) + IDENTITY], 1)
            gap = np.abs(cols[f'ni_pretax_{loss}_{p}'] - parts.sum(1))
            size = np.abs(parts).sum(1)
            assert (gap <= 1e-9 * size + 1e-6).all(), \
                f'ni_pretax_{loss}_{p} differs from the sum of its parts by up to {gap.max()}'
    parts = np.stack([cols[n] for n in parts_of('keep', 'mixed') + IDENTITY_AS], 1)
    gap = np.abs(cols['ni_pretax_as'] - parts.sum(1))
    assert (gap <= 1e-9 * np.abs(parts).sum(1) + 1e-6).all(), f'ni_pretax_as differs from its parts by {gap.max()}'
    assert np.array_equal(cols['ni_pretax'], cols['ni_pretax_erase_factor'])
    for c, v in cols.items():
        assert np.isfinite(v).all(), f'{c}: a missing value'
    bad = table[~table['ok']]
    assert bad.empty, 'controls missed:\n' + bad.to_string()
    return table


# ---- Summary ----

def top_share(x, w, units, p):
    """The share of the total of x going to the top fraction p of units ranked by x."""
    o = np.argsort(-x, kind='stable')
    cw = np.cumsum(units[o])
    cut = p * units.sum()
    inside = cw <= cut
    # The unit that crosses the cut is counted for the part of its weight inside it.
    k = int(inside.sum())
    top = float((w[o][inside] * x[o][inside]).sum())
    if k < len(o):
        frac = (cut - (cw[k - 1] if k else 0.0)) / units[o][k]
        top += frac * w[o][k] * x[o][k]
    return top / float((w * x).sum())


def summary(cols, df, w, year, ctx, kind):
    """The year's short report: the notes, the top shares of pre-tax national income and the Forbes records."""
    lines = [f'# National income on the {year} file', '', f'Control totals: {kind}. Records {len(w):,}; '
             f'weighted units {w.sum() / 1e6:,.1f} million.', '', '## Notes', '']
    lines += [f'- {n}' for n in ctx['notes']]
    dep = np.isin(item(df, 'age_range'), common.DEPENDENT_RANGES)
    adults = 1.0 + (item(df, 'married') == 1)
    lines += ['', '## Top shares of pre-tax national income', '',
              'Tax units other than dependent filers, ranked by the column; and adults in those units with the '
              "unit's income split equally between spouses (PSZ's unit), ranked by income per adult.", '',
              '| Column | Top 10% (units) | Top 1% (units) | Top 0.1% (units) | Top 1% (adults, equal split) |',
              '|---|---:|---:|---:|---:|']
    m = ~dep
    for c in ['ni_pretax_erase_factor', 'ni_pretax_keep_factor', 'ni_pretax_erase_none', 'ni_pretax_keep_none',
              'ni_pretax_erase_basic', 'ni_pretax_as', 'ni_factor_erase']:
        x = cols[c][m]
        ww = w[m]
        per = x / adults[m]
        sh = [top_share(x, ww, ww, p) for p in (0.1, 0.01, 0.001)] + [top_share(per, ww * adults[m], ww * adults[m], 0.01)]
        lines.append(f'| {c} | ' + ' | '.join(f'{100 * s:.1f}%' for s in sh) + ' |')
    rank = cols['ni_pretax'][m]
    lines += ['', '## Each column: total and the shares of the top groups', '',
              'Tax units other than dependent filers ranked by ni_pretax (dependent filers are in the total only). '
              '"Forbes" is the Forbes records\' share.', '',
              '| Column | Total ($ billion) | Top 1% | Top 0.1% | Forbes |', '|---|---:|---:|---:|---:|']
    o = np.argsort(-rank, kind='stable')
    cw = np.cumsum(w[m][o]) / w[m].sum()
    fo = ctx['forbes']['forbes']
    for c, v in cols.items():
        if not c.startswith(('ni_', 'tax_')):
            continue
        tot = float((w * v).sum())
        if abs(tot) < 1e6:
            lines.append(f'| {c} | {tot / BN:,.1f} | | | |')
            continue
        vm = (w[m] * v[m])[o]
        sh = [float(vm[cw <= p].sum()) / tot for p in (0.01, 0.001)]
        lines.append(f'| {c} | {tot / BN:,.1f} | {100 * sh[0]:.1f}% | {100 * sh[1]:.1f}% | '
                     f'{100 * float((w[fo] * v[fo]).sum()) / tot:.1f}% |')
    lines += ['', '## Units with negative pre-tax national income', '']
    for c in ['ni_pretax_erase_factor', 'ni_pretax_keep_factor']:
        neg = cols[c] < 0
        lines.append(f'- {c}: {w[neg].sum() / 1e6:.2f} million units, ${float((w[neg] * cols[c][neg]).sum()) / BN:,.1f} '
                     'billion in all')
    if fo.any():
        nw = float((w[fo] * item(df, 'net_worth')[fo]).sum())
        econ = float((w[fo] * cols['ni_factor_erase'][fo]).sum())
        lines += ['', '## Forbes records', '',
                  f'{int(fo.sum())} records, net worth ${nw / 1e12:,.2f} trillion; factor national income '
                  f'${econ / BN:,.1f} billion, {100 * econ / nw:.2f}% of net worth (BSYZ: economic income 5.6% of '
                  'wealth, which also counts half of realized gains).']
    return '\n'.join(lines) + '\n'


# ---- Running a year ----

def build(df, year, C, memo, run):
    """Every column for one year's records. Returns the columns and the context of notes."""
    w = item(df, 'weight')
    ctx = {'notes': [], 'earners': earners(df), 'wage_base': wage_base(year, run), 'memo': memo,
           'ownership': ownership_shares(year), 'year': year, 'run': run}
    ctx['cc'] = ccorp_share(df, w, 'by_wealth')
    ctx['cc_national'] = ccorp_share(df, w, 'national')
    ctx['products'] = products_taxes(year, C)
    scale = forbes_yield_scale(year, df, w, C, run)
    ctx['forbes'] = forbes_overlay(df, ctx['cc'], scale)
    ctx['forbes_national'] = forbes_overlay(df, ctx['cc_national'], scale)
    fo = ctx['forbes']
    ctx['notes'].append(f'Forbes overlay: yields times {scale[0]:.3f} (public stock) and {scale[1]:.3f} (private holdings)')
    for k in ['public_profit', 'ccorp_profit', 'pass_profit', 'corp_tax', 'corp_tax_us', 'corp_tax_abroad',
              'retained_c', 'dividends_c']:
        ctx['notes'].append(f'Forbes overlay {k}: {float((w * fo[k]).sum()) / BN:,.1f} bn')
    ctx['retirement'] = retirement_shares(df, w, ctx)
    cols = {}
    # 1. Compensation of employees (the wage column sets the pay that later rules read).
    for f in [wages_component, employer_health, employer_pension, employer_other_insurance, employer_payroll_tax]:
        cols.update(f(df, w, C, ctx))
    ctx['nonprofit'] = nonprofit_share(df, w, ctx['pay'].sum(1))
    # 2. Business, rental, corporate and interest income.
    for f in [proprietors, scorp, rent_owner, rent_tenant, dividends_c, retained_c, corp_tax]:
        cols.update(f(df, w, C, ctx))
    cols.update(interest(df, w, C, ctx, cols))
    # 3. The items spread over the income built so far.
    cols.update(other_items(df, w, C, ctx, cols))
    cols.update(production_taxes(df, w, C, ctx, cols))
    # 4. Pensions and social insurance, the totals and realized gains.
    cols.update(pension_identity(df, w, C, ctx, cols))
    cols.update(totals(cols))
    cols.update(realized_gains(df, w, sum(C.values())))
    return cols, ctx


def run_year(run, year, out):
    """Adds the columns to one year's file and writes them, with the checks and the summary, to <out>/<year>/."""
    t0 = time.time()
    path = FOLDER_FILE.format(run=run, year=year)
    df = pd.read_parquet(path, columns=READ)
    C, published, memo, kind = control_totals(year)
    cols, ctx = build(df, year, C, memo, run)
    w = item(df, 'weight')
    table = checks(cols, w, C, published, year, ctx['products'])
    folder = os.path.join(out, str(year))
    os.makedirs(folder, exist_ok=True)
    result = pd.concat([df[CARRIED].reset_index(drop=True), pd.DataFrame(cols)], axis=1)
    result.insert(0, 'year', year)
    result.to_parquet(os.path.join(folder, f'ni_{year}.parquet'), index=False)
    table.to_csv(os.path.join(folder, f'checks_{year}.csv'), index=False)
    with open(os.path.join(folder, f'summary_{year}.md'), 'w') as f:
        f.write(summary(cols, df, w, year, ctx, kind))
    say(f'{year}: {len(df):,} records, {len(cols)} columns, every check passed, {time.time() - t0:.0f} s; '
        f'written to {folder}')


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('--run', required=True, help='the folder of finished years: <run>/<year>/tilt/y<year>/file_<year>.parquet')
    ap.add_argument('--out', required=True, help='the output folder; each year goes in <out>/<year>/')
    ap.add_argument('--years', required=True, help='years, comma-separated, or a range such as 2015-2075')
    a = ap.parse_args()
    years = []
    for part in a.years.split(','):
        lo, _, hi = part.partition('-')
        years += list(range(int(lo), int(hi or lo) + 1))
    for y in years:
        run_year(a.run, y, a.out)


if __name__ == '__main__':
    main()
