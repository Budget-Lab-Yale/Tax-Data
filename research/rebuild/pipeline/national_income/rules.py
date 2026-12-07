"""National income allocated to tax units: the rules and tables that the pipeline's national income columns use.

Each component of national income is a published national total for the year (the table
resources/national_income/controls.csv) spread over the records by a rule that uses items the networks drew. This
module holds the tables, the record items the rules read, and the rules that the final configuration
(national_income/final.py, which the reweighting step calls) and the research tool national_income/switches.py both
use. The method follows Piketty, Saez and Zucman (PSZ) and Auten and Splinter (AS). Pre-tax national income moves the
pension and social insurance flows from workers to retirees, as in PSZ's programs: contributions are taken out,
benefits are put in, and the difference between them (the systems' primary surplus) is spread so that the total does
not change.

The settings are the section "national_income" of settings.json. FEATURES.md, "6. Output", describes the columns.
"""
import os

import numpy as np
import pandas as pd

from shared import common

assert 'national_income' in common.SETTINGS, \
    'the settings file has no national_income section; run.py run_settings adds the pipeline\'s own section'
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

# The items the research tool switches.py reads from the year file. Those in CARRIED are also written to its
# output, so that a report can group and rank the records without reading the year file again.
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


def wage_base(year, run, df):
    """The Social Security wage base of the year. Published bases are in the settings. A later year's base is the
    last published base grown as the average wage per worker grows in the files: the year's own records (df, the
    data frame in hand) against the file of the last published year, read from the run's folder of final files."""
    bases = {int(k): float(v) for k, v in S['payroll']['wage_base'].items()}
    if year in bases:
        return bases[year]
    last = max(bases)
    assert df is not None, f'the wage base of {year} needs the year\'s own records'
    then = read_year(run, last, ['weight', 'wages1', 'wages2'])
    return bases[last] * average_wage(df) / average_wage(then)


def average_wage(d):
    """The average wage per worker in a file: wages over the weighted count of people with wages."""
    w = d['weight'].to_numpy(float)
    pay = d[['wages1', 'wages2']].to_numpy(float)
    return float((w[:, None] * pay).sum() / (w[:, None] * (pay > 0)).sum())


def read_year(run, year, columns):
    """Another year's final file, read from the run's folder of final files (<run>/<year>/tilt/y<year>/). The
    national income columns of a projection year read two such files: the last year of the pension table (for
    benefits) and the last year with a published wage base. run.py makes those years finish first."""
    path = FOLDER_FILE.format(run=run, year=year)
    assert os.path.exists(path), f'national income for a later year needs {year}\'s final file, {path}'
    return pd.read_parquet(path, columns=columns)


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
    d = read_year(run, base, ['weight', 'value.equities', 'value.pass_throughs', 'value.re_fund'])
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
            d = read_year(run, last, READ)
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


# ---- Income missing from returns: the yearly amounts and AS's audit stand-in ----

def yearly_amounts(year, C):
    """The national amounts that the switches move, in dollars (switch_amounts.csv), among them AS's reporting gaps.
    An amount the table does not have for the year takes the last year's ratio to a control component (settings
    switches parameters amounts)."""
    t = pd.read_csv(os.path.join(RES, S['switches']['tables']['amounts']))
    out = {}
    for name, reference in S['switches']['parameters']['amounts'].items():
        if name.startswith('_'):
            continue
        rows = t[t['item'] == name].set_index('year')['value_bn']
        assert len(rows), f'no amount {name}'
        if year in rows.index:
            out[name] = float(rows[year]) * BN
        else:
            last = int(rows.index.max())
            out[name] = float(rows[last]) * BN / control_totals(last)[0][reference] * C[reference]
    return out


def as_ownership(year):
    """AS's ownership shares for the year (as_ownership.csv, their 2024 workbook, 2015-2019). A later year has the
    last year's shares."""
    t = pd.read_csv(os.path.join(RES, S['switches']['tables']['as_ownership'])).set_index('year')
    return t.loc[min(year, int(t.index.max()))].to_dict()


def business_parts(df):
    """Reported net business income by type: Schedule C, farm, partnership, S corporation."""
    return {'sole_prop': item(df, 'sole_prop'), 'farm': item(df, 'farm'), 'partnership': partnership_net(df),
            'scorp': scorp_net(df)}


def group_shares(key, units, w, cuts, shares, base, what):
    """A total split among groups of units ranked by key, and within a group in proportion to base.

    1. Units (records with units > 0, counted by weight x units) are ranked by key, lowest first.
    2. cuts are the upper ends of the groups as shares of the ranked units (0.5, 0.9, ... , 1); shares are the
       groups' parts of the total.
    3. Within a group each record gets its part in proportion to base.
    A group whose base sums to zero stops the run. Returns record shares whose weighted sum is 1."""
    inside = units > 0
    pct = np.full(len(key), np.nan)
    pct[inside] = weighted_percentile(key[inside], (w * units)[inside]) / 100.0
    out = np.zeros(len(key))
    lo = 0.0
    total = float(sum(shares))
    for hi, s in zip(cuts, shares):
        m = inside & (pct >= lo) & (pct < (hi if hi < 1 else 2.0))
        out[m] = (s / total) * share(base * m, w, f'{what}: group up to {hi}')[m]
        lo = hi
    return out


def audit_shares(df, w):
    """The stand-in for AS's allocation of underreported income (AS online appendix, pages 18-21).

    AS spread underreported income with cells from the IRS random audits (reported income group by ratio of
    underreporting to reported income). The cells are not public. This stand-in uses what AS publish.
    1. 5% goes to non-filers (appendix page 20), an equal amount to each non-filing unit under 65 (AS 2025 update,
       page 14).
    2. The rest goes to filers by the group of reported AGI they are in. The groups' parts of underreported income
       are Johns and Slemrod's for the 2001 audits (AS workbook sheet C20), which AS say their method reproduces
       (appendix page 17). They are used in every year; AS use the 2012-2013 audits from 2012 on (appendix page 20,
       footnote 35), whose cells are not public.
    3. Within a group AS draw each return's underreporting at random from the audit cells. Here it goes in proportion
       to the return's business and rental income in absolute value and its wages, each weighted by the audits'
       underreported dollars per reported dollar for that type of income (appendix Table B3, all returns).
    Returns record shares whose weighted sum is 1."""
    A = S['switches']['parameters']['audit']
    filer = item(df, 'filer') == 1
    young_nonfiler = ~filer & (item(df, 'age1') < 65) & ~np.isin(item(df, 'age_range'), common.DEPENDENT_RANGES)
    parts = business_parts(df)
    rents = item(df, 'rent') - item(df, 'rent_loss') + item(df, 'farm_rent')
    business = sum(np.abs(v) for v in parts.values()) + np.abs(rents)
    base = float(A['weight_business']) * business + float(A['weight_wages']) * item(df, 'wages')
    to_filers = group_shares(item(df, 'calc_agi'), filer.astype(float), w, A['agi_group_upper'], A['agi_group_share'],
                             base, 'underreported income')
    f = float(A['nonfiler_share'])
    return f * share(young_nonfiler.astype(float), w, 'non-filers under 65') + (1 - f) * to_filers
