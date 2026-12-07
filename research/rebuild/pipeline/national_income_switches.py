"""National income allocated to tax units under named switches.

Piketty, Saez and Zucman (PSZ) and Auten and Splinter (AS) allocate the same national income to people by different
rules. This module makes each rule on which they differ a switch with a PSZ value and an AS value, and builds pre-tax
national income for any set of switch values. The switches, their values, the page of each paper that states the rule,
and the three presets are in settings.json, section national_income, block "switches":

- ours: the values that reproduce national_income.py as it stands. The module checks, record by record, that the
  switch rules at these values give the same columns as national_income.py, and writes national_income.py's own file.
- psz: every switch at PSZ's latest stated rule.
- as: every switch at AS's rule (their 2024 paper with the 2025 update).

How one set of switch values becomes a file (the function allocate):

1. The year's amounts that do not depend on any switch are built once (year_base): pay per person, the employer
   pension, insurance and payroll tax columns, the Forbes yields, the national amounts that the switches move.
2. Each component of national income is then built by its rule under the switch values. A component's column always
   sums to the component's control total, whatever the switches: a switch changes who receives the dollars, never how
   many there are. Where AS count dollars under another heading (S corporation profits that AS treat as C corporation
   retained earnings), the dollars stay in our component's column and are spread by AS's rule.
3. The pension and social insurance flows are added, and the columns are summed to pre-tax national income.
4. The checks of national_income.py are repeated: every column against its control to the dollar, the total against
   national income, no missing values.
5. For effective tax rates, the federal part of the corporate tax and the federal taxes on production are written
   with the same record shares as the income columns they belong to, so that a tax counted as income is counted as
   tax paid by the same records under every set of switch values.

Run:  python national_income_switches.py --run <final folder> --out <folder> --years 2019 --presets ours,psz,as
A preset can be changed in place: "psz+passthrough_losses=keep" is the psz preset with one switch moved.
The top shares and the decomposition are computed from allocate() by the scripts in the switches folder of
/nfs/roberts/scratch/pi_nrs36/jar335/rebuild/explore/2026-11-13/national_income/.
"""
import argparse
import os
import time

import numpy as np
import pandas as pd

import national_income as NI
from shared import common

S = NI.S
SW = S['switches']
PAR = SW['parameters']
BN = NI.BN
item, share, spread, positive = NI.item, NI.share, NI.spread, NI.positive

# The items read from the year file: those national_income.py reads and eight more that the papers' rules and the
# units use (real estate taxes on the return, the statutory adjustments and taxable Social Security inside AGI, trust
# and estate income, the age of a dependent filer, whether the unit itemizes, the rank on the Forbes list, capital
# gain distributions).
READ = NI.READ + ['salt_prop', 'adjustments', 'ss_taxable', 'dep_filer_age', 'estate', 'calc_itemizing',
                  'billionaire_rank', 'kg_dist']

# The columns of one allocation, in the order they are built. The first sixteen are components of national income and
# each sums to a control total. The last six are the pension and social insurance flows, which sum to zero by system.
COMPONENT_CONTROLS = {'wages': ['wages'], 'employer_health': ['employer_health'],
                      'employer_pension': ['employer_pension'],
                      'employer_other_insurance': ['employer_other_insurance'],
                      'employer_payroll_tax': ['employer_payroll_tax'], 'proprietors': ['proprietors'],
                      'scorp': ['scorp'], 'rent_owner': ['rent_owner'], 'rent_tenant': ['rent_tenant'],
                      'dividends_c': ['dividends_c'], 'dividends_gov': ['dividends_gov'], 'retained_c': ['retained_c'],
                      'corp_tax': NI.CORP_TAX_ROWS, 'interest': ['interest'], 'other': ['other'],
                      'production_tax_net': NI.PRODUCTION_ROWS}
PENSION_FLOWS = ['pension_contrib', 'pension_benefits', 'pension_surplus']
SOCIAL_INSURANCE_FLOWS = ['si_contrib', 'si_benefits', 'si_surplus']
# The columns a federal effective tax rate needs beside the income columns (allocate), and their names in the file.
TAX_COLUMNS = {'tax_corp_federal': 'tax_corp_federal', 'tax_production_federal': 'tax_production_federal',
               'payroll_addback': 'ni_payroll_addback'}


def say(*parts):
    print(*parts, flush=True)


# ---- Switch values and presets ----

def switch_names():
    return [k for k in SW['switch'] if not k.startswith('_')]


def preset(spec):
    """The switch values of a preset. spec is a preset's name, optionally followed by changes: 'psz' or
    'psz+passthrough_losses=keep+imputed_rent=as_real_estate_taxes'. Stops on a name or a value that the settings do
    not list."""
    name, *changes = spec.split('+')
    assert name in SW['presets'], f'no preset {name}; the presets are {list(SW["presets"])}'
    values = {k: v for k, v in SW['presets'][name].items() if not k.startswith('_')}
    for change in changes:
        k, _, v = change.partition('=')
        values[k] = v
    check_values(values)
    return values


def check_values(values):
    names = switch_names()
    assert sorted(values) == sorted(names), f'switches missing {set(names) - set(values)}, not known {set(values) - set(names)}'
    for k, v in values.items():
        assert v in SW['switch'][k]['values'], f'{k}: no value {v}; the values are {list(SW["switch"][k]["values"])}'


def check_settings():
    """The presets must agree with each switch's own psz, as and ours entries, so the two cannot drift apart."""
    for p in ['ours', 'psz', 'as']:
        check_values(preset(p))
        for k in switch_names():
            assert SW['presets'][p][k] == SW['switch'][k][p], f'preset {p} and switch {k} disagree'


# ---- Tables ----

def yearly_amounts(year, C):
    """The national amounts that a switch moves, in dollars (switch_amounts.csv). An amount the table does not have
    for the year takes the last year's ratio to a control component (settings switches parameters amounts)."""
    t = pd.read_csv(os.path.join(NI.RES, SW['tables']['amounts']))
    out = {}
    for name, reference in PAR['amounts'].items():
        if name.startswith('_'):
            continue
        rows = t[t['item'] == name].set_index('year')['value_bn']
        assert len(rows), f'no amount {name}'
        if year in rows.index:
            out[name] = float(rows[year]) * BN
        else:
            last = int(rows.index.max())
            out[name] = float(rows[last]) * BN / NI.control_totals(last)[0][reference] * C[reference]
    return out


def as_ownership(year):
    """AS's ownership shares for the year (as_ownership.csv, their 2024 workbook, 2015-2019). A later year has the
    last year's shares."""
    t = pd.read_csv(os.path.join(NI.RES, SW['tables']['as_ownership'])).set_index('year')
    return t.loc[min(year, int(t.index.max()))].to_dict()


def psz_sole_share(year):
    """Sole proprietors' share of proprietors' income in PSZ's series (psz_business_split.csv, 2015-2019); farms count
    with sole proprietors and the rest is partnerships. Two vintages: PSZ's 2022 appendix (by_type) and PSZ's 2026
    workbook (by_type_psz_2026). A later year has the last year's share."""
    t = pd.read_csv(os.path.join(NI.RES, SW['tables']['business_split'])).set_index('year')
    row = t.loc[min(year, int(t.index.max()))]
    return {'by_type': float(row['sole_share']), 'by_type_psz_2026': float(row['sole_share_psz2026'])}


def psz_yearly_shares(year):
    """PSZ's yearly shares from the national totals their 2022 programs read (psz_owner_and_partnership_shares.csv,
    2015-2019): households' part of C corporation equity income, the capital part of partnership income, the yields
    that turn interest and S corporation income into wealth, and the Forbes 400's wealth and households' C
    corporation equity in PSZ's totals. A later year has the last year's values."""
    t = pd.read_csv(os.path.join(NI.RES, SW['tables']['psz_shares'])).set_index('year')
    return t.loc[min(year, int(t.index.max()))].to_dict()


def owner_shares(year, value, base):
    """The shares of C corporation equity held by households, retirement plans, and nonprofits and government.
    - financial_accounts: the Financial Accounts with funds looked through (national_income.py).
    - psz_equal_yield: PSZ's split of C corporation equity income between households and pension funds, which gives
      both the same yield and nonprofits nothing (PSZ's programs, build_usdina.do line 1603 and the totals
      ttfkequ_c and ttfkpen_eq).
    - as_workbook: AS's shares."""
    if value == 'financial_accounts':
        return NI.ownership_shares(year)
    if value == 'psz_equal_yield':
        h = float(base['psz_shares']['c_equity_household_share'])
        return {'household': h, 'retirement': 1.0 - h, 'nonprofit': 0.0}
    a = base['as_ownership']
    out = {'retirement': float(a['equity_retirement']), 'nonprofit': float(a['equity_nonprofit'])}
    out['household'] = 1.0 - out['retirement'] - out['nonprofit']
    assert abs(out['household'] - float(a['equity_household'])) < 1e-4
    return out


# ---- Bases that several rules share ----

def fiscal_income(df):
    """Income on the return before adjustments, as both papers' "fiscal income": AGI plus the statutory adjustments
    and tax-exempt interest, less the taxable part of Social Security and unemployment benefits."""
    return (item(df, 'calc_agi') + item(df, 'adjustments') + item(df, 'exempt_int') - item(df, 'ss_taxable')
            - item(df, 'ui'))


def business_parts(df):
    """Reported net business income by type: Schedule C, farm, partnership, S corporation."""
    return {'sole_prop': item(df, 'sole_prop'), 'farm': item(df, 'farm'), 'partnership': NI.partnership_net(df),
            'scorp': NI.scorp_net(df)}


def group_shares(key, units, w, cuts, shares, base, what):
    """A total split among groups of units ranked by key, and within a group in proportion to base.

    1. Units (records with units > 0, counted by weight x units) are ranked by key, lowest first.
    2. cuts are the upper ends of the groups as shares of the ranked units (0.5, 0.9, ... , 1); shares are the
       groups' parts of the total.
    3. Within a group each record gets its part in proportion to base.
    A group whose base sums to zero stops the run. Returns record shares whose weighted sum is 1."""
    inside = units > 0
    pct = np.full(len(key), np.nan)
    pct[inside] = NI.weighted_percentile(key[inside], (w * units)[inside]) / 100.0
    out = np.zeros(len(key))
    lo = 0.0
    total = float(sum(shares))
    for hi, s in zip(cuts, shares):
        m = inside & (pct >= lo) & (pct < (hi if hi < 1 else 2.0))
        out[m] = (s / total) * share(base * m, w, f'{what}: group up to {hi}')[m]
        lo = hi
    return out


def audit_shares(df, w, fiscal):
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
    A = PAR['audit']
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


def linked_partnership_shares(df, w, fiscal):
    """AS's "linked partnership excess depreciation distribution" (AS 2025 update, page 13, footnote 17): the part of
    partnership excess depreciation that goes to returns with negative fiscal income and to five groups of returns
    ranked by fiscal income, and within a group in proportion to the absolute value of partnership net income.
    Returns are the filers other than dependent filers. Returns record shares whose weighted sum is 1."""
    L = PAR['linked_depreciation']
    returns = (item(df, 'filer') == 1) & ~np.isin(item(df, 'age_range'), common.DEPENDENT_RANGES)
    base = np.abs(NI.partnership_net(df))
    negative = returns & (fiscal < 0)
    out = float(L['negative_share']) * share(base * negative, w, 'partnership income, negative fiscal income')
    rest = group_shares(fiscal, returns.astype(float), w, L['group_upper'], L['group_share'], base * ~negative,
                        'partnership depreciation')
    return out + (1 - float(L['negative_share'])) * rest


def smoothed_gains(df, w):
    """PSZ's smoothed realized gains (PSZ update log, pages 6-7): each unit's positive realized gains averaged with
    those of its nearest neighbours by wealth. Records are ranked by net worth and each takes the weighted average
    over itself and the records next to it (settings: neighbours on each side)."""
    k = int(PAR['psz_equity_wealth']['neighbours_each_side'])
    g = positive(item(df, 'capital_gains'))
    o = np.argsort(item(df, 'net_worth'), kind='stable')
    cg = np.concatenate([[0.0], np.cumsum((w * g)[o])])
    cw = np.concatenate([[0.0], np.cumsum(w[o])])
    i = np.arange(len(o))
    lo, hi = np.maximum(i - k, 0), np.minimum(i + k + 1, len(o))
    out = np.empty(len(o))
    out[o] = (cg[hi] - cg[lo]) / (cw[hi] - cw[lo])
    return out


def household_equity_shares(df, w, rule, cc, apart):
    """Each record's share of the corporate equity that households hold outside retirement accounts, among the
    records not set apart (the Forbes records, when a rule gives them their own amount).

    - holdings (ours): stocks and stock funds, a fixed share of trusts, and the C corporation share cc of business
      equity.
    - as_dividends_and_gains (AS 2024 pages 2195-2197): three quarters by dividends, one quarter by realized gains.
    - psz_dividends_and_smoothed_gains (PSZ update log pages 6-7): half by qualified dividends, half by smoothed
      realized gains.
    Under the last two, the equity of private C corporations (cc times business equity) keeps its share of the total
    and follows business equity, since neither paper's proxies see it; with cc zero everything follows the proxies."""
    free = ~apart
    public, private_c = NI.household_equity(df, cc, apart)
    hp, hc = float((w * public).sum()), float((w * private_c).sum())
    if rule == 'holdings':
        return share(public + private_c, w, 'household equity')
    if rule == 'as_dividends_and_gains':
        gains = positive(item(df, 'capital_gains') + item(df, 'other_gains')) * free
        proxy = 0.75 * share(item(df, 'dividends') * free, w, 'dividends') + 0.25 * share(gains, w, 'gains')
    else:
        assert rule == 'psz_dividends_and_smoothed_gains', rule
        proxy = (0.5 * share(item(df, 'div_pref') * free, w, 'qualified dividends')
                 + 0.5 * share(smoothed_gains(df, w) * free, w, 'smoothed gains'))
    if hc == 0:
        return proxy
    return hp / (hp + hc) * proxy + hc / (hp + hc) * share(private_c, w, 'private C corporations')


def retirement_shares(df, w, value, base):
    """Each record's share of the assets held through pension plans and retirement accounts.

    - scf_accounts_mixed_standins (ours): national_income.py's rule (retirement_shares there).
    - psz_pension_wealth (PSZ update log page 8; PSZ's programs, build_usdina.do lines 511-548): all of it 60% by
      taxable pensions and taxable IRA withdrawals, 30% by the unit's wages above the median wage of units with
      wages, and 10% by non-taxable pensions. PSZ rank filers' wages after allowing for non-filers; the file holds
      non-filers, so the median is taken over every record with wages.
    - as_accounts_and_earned_income (AS 2024 pages 2195 and 2198; appendix page 24): defined contribution accounts
      by the accounts in the file, defined benefit plans by AS's earned income. The defined benefit part is AS's own
      share of the year (as_ownership.csv, db_share: 46.5% in 2019, the input frdb of AS's program), one share for
      every kind of retirement income, as in AS.
    - as_rule_measured_db_shares: the same rule with the defined benefit part measured (retirement_db_shares.csv):
      one share for corporate equity (20.9% in 2019), another for pension plans' interest (89.4%). An alternative
      to AS's share, whose workbook formula counts 401(k) plans with defined benefit plans."""
    legacy = base['retirement_legacy']
    if value == 'scf_accounts_mixed_standins':
        return legacy
    if value == 'psz_pension_wealth':
        wages = item(df, 'wages')
        median = float(common.wquantile(wages[wages > 0], w[wages > 0], [0.5])[0])
        v = (0.6 * share(item(df, 'txbl_pens_dist') + item(df, 'txbl_ira_dist'), w, 'taxable pensions and IRAs')
             + 0.3 * share(positive(wages - median), w, 'wages above the median')
             + 0.1 * share(item(df, 'nontxbl_pens_dist'), w, 'non-taxable pensions'))
        return {'equity': v, 'other': v, 'equity_as': v, 'db_proxy': legacy['db_proxy'],
                'db_proxy_as': legacy['db_proxy_as']}
    if value == 'as_accounts_and_earned_income':
        f_equity = f_other = float(base['as_ownership']['db_share'])
    else:
        assert value == 'as_rule_measured_db_shares', value
        f_equity, f_other = base['db_shares']['db_share_equity'], base['db_shares']['db_share_interest']
    dc = positive(item(df, 'value.dc') + item(df, 'value.db'))
    stock = dc * item(df, 'w_dc_stock_share')
    equity = (1 - f_equity) * share(stock, w, 'retirement stock') + f_equity * legacy['db_proxy_as']
    other = ((1 - f_other) * share(dc - stock, w, 'retirement assets other than stock')
             + f_other * legacy['db_proxy_as'])
    return {'equity': equity, 'other': other, 'equity_as': equity, 'db_proxy': legacy['db_proxy'],
            'db_proxy_as': legacy['db_proxy_as']}


def no_overlay(n):
    """The Forbes overlay turned off: no record set apart, no dollars."""
    zero = np.zeros(n)
    out = {k: zero for k in ['corp_tax', 'corp_tax_us', 'corp_tax_abroad', 'dividends_c', 'retained_c', 'scorp',
                             'proprietors', 'public_profit', 'ccorp_profit', 'pass_profit']}
    out['forbes'] = np.zeros(n, bool)
    return out


# ---- The year's amounts that no switch changes ----

def year_base(df, year, C, memo, run):
    """Everything that is the same under every set of switch values: pay per person, the columns no switch touches,
    the Forbes yields, the tables, and the bases several rules share. Built once per year."""
    w = item(df, 'weight')
    ctx = {'notes': [], 'earners': NI.earners(df), 'wage_base': NI.wage_base(year, run), 'memo': memo, 'year': year,
           'run': run, 'products': NI.products_taxes(year, C)}
    base = {'ctx': ctx, 'w': w, 'year': year, 'C': C, 'cols': {}}
    base['cc_by_wealth'] = NI.ccorp_share(df, w, 'by_wealth')
    base['forbes_scale'] = NI.forbes_yield_scale(year, df, w, C, run)
    base['retirement_legacy'] = NI.retirement_shares(df, w, ctx)
    for f in [NI.wages_component, NI.employer_pension, NI.employer_other_insurance, NI.employer_payroll_tax]:
        base['cols'].update(f(df, w, C, ctx))
    base['amounts'] = yearly_amounts(year, C)
    base['as_ownership'] = as_ownership(year)
    base['psz_sole_share'] = psz_sole_share(year)
    base['psz_shares'] = psz_yearly_shares(year)
    t = pd.read_csv(os.path.join(NI.RES, SW['tables']['retirement_db_shares'])).set_index('year')
    base['db_shares'] = t.loc[min(year, int(t.index.max()))].to_dict()
    base['fiscal'] = fiscal_income(df)
    base['nonprofit_as'] = NI.nonprofit_share(df, w, ctx['pay'].sum(1))
    base['forbes_records'] = item(df, 'billionaire') == 1
    # The 400 richest records on the Forbes list, which PSZ's adjustment covers (build_usdina.do lines 916-997).
    rank = df['billionaire_rank'].to_numpy(float)
    assert np.isfinite(rank[base['forbes_records']]).all(), 'a Forbes record without a rank'
    base['forbes_400'] = base['forbes_records'] & (rank <= 400)
    base['dependent'] = np.isin(item(df, 'age_range'), common.DEPENDENT_RANGES)
    base['lazy'] = {}
    return base


def lazy(base, name, build):
    """A shared base that only some switch values need, built the first time it is asked for."""
    if name not in base['lazy']:
        base['lazy'][name] = build()
    return base['lazy'][name]


# ---- The rules, one function per component ----

def add_piece(state, name, dollars):
    """Keeps a named piece of a column (for example the misreported income inside the business columns), so that a
    report can say who receives it. Pieces of the same name are added together."""
    state['pieces'][name] = state['pieces'].get(name, 0.0) + dollars


# The part of the income missing from returns that each value of underreported_income sends by AS's rule (the audit
# stand-in). The rest of it stays where PSZ's rule puts it: wages in proportion to wages, business and rental income
# with the rest of each component's gap. blend_psz_as_50 is the average of the two rules, record by record.
WEIGHT_ON_AS = {'with_the_gap': 0.0, 'blend_psz_as_50': 0.5, 'as_audit_shares': 1.0,
                'as_audit_shares_bea_allowances': 1.0}


def reporting_gaps(base, value):
    """The national amounts of income missing from returns under a value of the switch underreported_income, by kind
    of income.
    - as_audit_shares and blend_psz_as_50 (AS appendix pages 18-21): AS's reporting gaps, the difference between the
      national accounts and AS's tax data, for wages, S corporation income, rents and farm income (AS's program
      inputs, in switch_amounts.csv); for nonfarm proprietors, BEA's misreporting allowance (NIPA Table 7.14).
    - otherwise: BEA's allowances for wages, nonfarm proprietors and S corporations, and nothing for rents and farms.
    Under with_the_gap only the S corporation amount is read, to size S corporation exempt income."""
    A = base['amounts']
    if value in ('as_audit_shares', 'blend_psz_as_50'):
        return {'wages': A['as_gap_wages'], 'scorp': A['as_gap_scorp'], 'rents': A['as_gap_rents'],
                'farm': A['as_gap_farm'], 'proprietors': A['misreporting_proprietors']}
    return {'wages': A['misreporting_wages'], 'scorp': A['misreporting_scorp'], 'rents': 0.0, 'farm': 0.0,
            'proprietors': A['misreporting_proprietors']}


def off_records_apart(shares, apart, w, what):
    """Record shares with the records set apart left out, and scaled so that the weighted shares again sum to 1. The
    records set apart are the Forbes records when the overlay gives them their measured business income: they then
    take no part of a business amount spread by a general rule. With no record set apart the shares are unchanged."""
    if not apart.any():
        return shares
    return share(shares * ~apart, w, what)


def audit_for_business(df, w, base, apart):
    """The audit stand-in's record shares for business and rental income: audit_shares, with the records set apart
    left out."""
    audit = lazy(base, 'audit', lambda: audit_shares(df, w, base['fiscal']))
    return off_records_apart(audit, apart, w, 'audit shares off the records set apart')


def wages_rule(df, w, C, base, sw, state, health_shares):
    """Wages. PSZ and ours: Social Security wages times one factor, so everything in the wage total that is not on
    Forms W-2 goes in proportion to wages. Two parts of the total can go another way.
    1. Wages missing from returns (switch underreported_income). AS: the amount (AS's reporting gap, or BEA's
       allowance of NIPA Table 7.18) goes by the audit stand-in (audit_shares). The blend: half of AS's reporting
       gap goes by the audit stand-in and half stays in proportion to wages.
    2. Contributions to flexible spending accounts, which the national accounts count in wages (switch
       employer_insurance_and_fsa). AS (appendix pages 23-24): they go with the record shares of employer health
       insurance (health_shares).
    The rest of the column stays in proportion to wages."""
    col = base['cols']['ni_wages']
    moved, extra = 0.0, np.zeros(len(w))
    a = WEIGHT_ON_AS[sw['underreported_income']]
    if a > 0:
        m = reporting_gaps(base, sw['underreported_income'])['wages']
        audit = lazy(base, 'audit', lambda: audit_shares(df, w, base['fiscal']))
        add_piece(state, 'misreported income by the audit stand-in (AS)', a * m * audit)
        if a < 1:
            add_piece(state, 'misreported income by the gap rule (PSZ)', (1 - a) * m * col / C['wages'])
        moved, extra = moved + a * m, extra + a * m * audit
    if sw['employer_insurance_and_fsa'] == 'as_like_health_insurance':
        f = base['amounts']['fsa_contributions']
        add_piece(state, 'flexible spending account contributions like health insurance (AS)', f * health_shares)
        moved, extra = moved + f, extra + f * health_shares
    if moved == 0.0:
        return col
    assert moved < C['wages']
    return col * (1 - moved / C['wages']) + extra


def employer_health_rule(df, w, C, base, sw):
    """Employer health insurance.
    - pay_up_to_median (ours): national_income.py's rule.
    - psz_per_worker: an equal amount for each person with pay. PSZ give a fixed amount per covered worker, with
      coverage from the CPS (PSZ 2018 page 567); the file has no coverage item, so every worker counts as covered.
    - as_w2_groups (AS appendix pages 22-23): the total split among groups of units ranked by AGI with the parts AS
      measured on Forms W-2 for 2015 (AS workbook sheet C11), and within a group in proportion to wages. AS's groups
      hold equal numbers of tax units, non-filers included (appendix footnote 45); here they are of all units other
      than dependent filers."""
    value = sw['employer_health']
    ctx = base['ctx']
    if value == 'pay_up_to_median':
        return NI.employer_health(df, w, C, dict(ctx, notes=[]))['ni_employer_health']
    if value == 'psz_per_worker':
        return spread(C['employer_health'], (ctx['pay'] > 0).sum(1).astype(float), w, 'employer health per worker')
    H = PAR['as_health']
    units = (~base['dependent']).astype(float)
    return C['employer_health'] * group_shares(item(df, 'calc_agi'), units, w, H['agi_group_upper'],
                                               H['agi_group_share'], ctx['pay'].sum(1), 'employer health')


def psz_partnership_parts(df, w):
    """The capital part and the labor part of each record's positive partnership income, as PSZ's programs split it
    (build_usdina.do lines 352-386): the capital part is 75% of passive income, 25% of active income, and a further
    75% of the active income above the 99.99th percentile of wages; the labor part is the rest. Passive and active
    income are the record's positive net partnership income divided in proportion to its passive and active
    profits."""
    active, passive = positive(item(df, 'part_active')), positive(item(df, 'part_passive'))
    income = positive(NI.partnership_net(df))
    passive_share = np.divide(passive, active + passive, out=np.zeros(len(w)), where=(active + passive) > 0)
    wages = item(df, 'wages')
    top = float(common.wquantile(wages[wages > 0], w[wages > 0], [0.9999])[0])
    active_income = (1 - passive_share) * income
    capital = 0.75 * passive_share * income + 0.25 * active_income + 0.75 * positive(active_income - top)
    return capital, income - capital


def proprietors_rule(df, w, C, base, sw, fo, state):
    """Proprietors' income: Schedule C, farm and partnership income.

    The control total is reported income plus a gap. The gap holds BEA's allowance for misreported income, the excess
    of tax depreciation over economic depreciation, and other differences.
    1. Business types (switch business_types). pooled: one control and one gap for the three types. by_type and
       by_type_psz_2026: the control is split between sole proprietors (with farms) and partnerships in PSZ's
       proportions of the year (psz_business_split.csv, the 2022 or the 2026 vintage), each with its own gap.
    2. Pieces of the gap that a switch gives to AS's rule are taken out of the control first:
       - misreported income (underreported_income at one of AS's values): NIPA Table 7.14's allowance less the
         Schedule C income that non-filing records already carry, and AS's reporting gap for farm income, by the
         audit stand-in. Under the blend, half of it; the other half stays in the control and goes with the gap;
       - excess depreciation (partnership_excess_depreciation = as_2025_linked): NIPA's capital consumption
         adjustment for nonfarm proprietors; 85% of partnerships' section 179 expensing on the return is added back
         to the return, and the rest goes by AS's linked partnership distribution (linked_partnership_shares). S
         corporations' expensing is not added back here: the adjustment is the proprietors' (NIPA Table 1.12
         line 37) and does not cover S corporations;
       - the income of tax-exempt partners (tax_exempt_partners = as_ten_percent): 10% of all partnership income,
         half by AS's rule for nonprofits and half by AS's stand-in for defined benefit claims. All partnership
         income is the partnership income on individual returns divided by the part of the whole that individuals
         receive in AS's source (81%: Love 2021 gives 10% to tax-exempt owners and 9% to trusts and estates).
    3. Non-filers (switch nonfilers_in_business_gap). share_the_gap: a non-filing record takes its share of the gap
       like any other. as_keep_own_income (AS appendix pages 5-6 and 19-20): non-filing records keep their reported
       business income (without their losses when losses are erased) and are left out of step 4, because BEA's
       misreporting allowance already contains non-filers' sole proprietor income.
    4. What is left of the control is spread by PSZ's rule (national_income.py, losses_two_ways) with reported
       losses erased or kept (switch passthrough_losses). With the types apart and partnership_income_split =
       psz_capital_and_labor, partnerships' dollars go by PSZ's capital and labor parts instead
       (psz_partnership_parts).
    The Forbes records get the overlay's profit when the overlay is on, and then take no part of the pieces of
    step 2 that are spread over business income."""
    T = PAR['business_types']
    parts = business_parts(df)
    forbes_total = float((w * fo['proprietors']).sum())
    vintage = 'by_type' if sw['business_types'] == 'pooled' else sw['business_types']
    partnership_control = (1 - base['psz_sole_share'][vintage]) * C['proprietors']
    # 1. The control by type, each less its part of the Forbes records' dollars.
    keep = 1 - forbes_total / C['proprietors']
    total = {'partnership': partnership_control * keep, 'sole': (C['proprietors'] - partnership_control) * keep}
    extra = np.zeros(len(w))
    # The misreported dollars that stay with the gap under the blend, by type (none under every other value).
    misreported_in_gap = {'partnership': 0.0, 'sole': 0.0}
    # 2. The pieces that go by AS's rules.
    a = WEIGHT_ON_AS[sw['underreported_income']]
    if a > 0:
        # BEA counts all of non-filers' Schedule C income as misreported. The file already has it on the non-filing
        # records, so AS's step of taking it out of the allowance is repeated here (AS appendix, pages 19-20).
        gaps = reporting_gaps(base, sw['underreported_income'])
        nonfilers_own = float((w * item(df, 'sole_prop') * (item(df, 'filer') != 1)).sum())
        m = gaps['proprietors'] - nonfilers_own
        assert m > 0, 'non-filers report more Schedule C income than the misreporting allowance'
        state['notes'].append(f'misreported proprietors\' income {gaps["proprietors"] / BN:,.1f} bn less '
                              f'non-filers\' own Schedule C income {nonfilers_own / BN:,.1f} bn; farm reporting gap '
                              f'{gaps["farm"] / BN:,.1f} bn; part by the audit stand-in {a:.2f}')
        by_type = {'partnership': float(T['partnership_share_of_misreporting']) * m,
                   'sole': (1 - float(T['partnership_share_of_misreporting'])) * m + gaps['farm']}
        for k, v in by_type.items():
            total[k] -= a * v
            misreported_in_gap[k] = (1 - a) * v
        audit = audit_for_business(df, w, base, fo['forbes'])
        add_piece(state, 'misreported income by the audit stand-in (AS)', a * (m + gaps['farm']) * audit)
        extra = extra + a * (m + gaps['farm']) * audit
    if sw['partnership_excess_depreciation'] == 'as_2025_linked':
        d = base['ctx']['memo']['proprietors_nonfarm_ccadj']
        total['partnership'] -= float(T['partnership_share_of_excess_depreciation']) * d
        total['sole'] -= (1 - float(T['partnership_share_of_excess_depreciation'])) * d
        expensing = float(PAR['linked_depreciation']['expensing_added_back']) * item(df, 'part_179') * ~fo['forbes']
        on_returns = float((w * expensing).sum())
        assert on_returns <= d, 'expensing on returns exceeds the capital consumption adjustment'
        linked = lazy(base, 'linked', lambda: linked_partnership_shares(df, w, base['fiscal']))
        linked = off_records_apart(linked, fo['forbes'], w, 'linked distribution off the records set apart')
        add_piece(state, 'proprietors\' excess depreciation by expensing and the linked distribution (AS)',
                  expensing + (d - on_returns) * linked)
        extra = extra + expensing + (d - on_returns) * linked
        state['notes'].append(f'excess depreciation {d / BN:,.1f} bn: {on_returns / BN:,.1f} bn to partnerships\' '
                              'expensing on returns, the rest by the linked partnership distribution')
    if sw['tax_exempt_partners'] == 'as_ten_percent':
        E = PAR['tax_exempt_partners']
        on_returns = float((w * parts['partnership']).sum())
        assert on_returns > 0, 'partnership income on returns is not positive'
        t = float(E['share']) / (1 - float(E['share']) - float(E['fiduciary_share'])) * on_returns
        total['partnership'] -= t
        to_exempt = t * (0.5 * base['nonprofit_as'] + 0.5 * base['retirement_legacy']['db_proxy_as'])
        add_piece(state, 'partnership income of tax-exempt owners (AS)', to_exempt)
        extra = extra + to_exempt
        state['notes'].append(f'tax-exempt partners: {t / BN:,.1f} bn, from partnership income on returns of '
                              f'{on_returns / BN:,.1f} bn')
    # 3. Non-filers under AS's rule keep their own reported income and are left out of the gap rule. Where reported
    #    losses are erased, theirs are erased too.
    apart = fo['forbes']
    if sw['nonfilers_in_business_gap'] == 'as_keep_own_income':
        nonfiler = (item(df, 'filer') != 1) & ~fo['forbes']
        own_income = (lambda x: x) if sw['passthrough_losses'] == 'keep' else positive
        own = {'sole': (own_income(parts['sole_prop']) + own_income(parts['farm'])) * nonfiler,
               'partnership': own_income(parts['partnership']) * nonfiler}
        for k, v in own.items():
            total[k] -= float((w * v).sum())
            extra = extra + v
        apart = apart | nonfiler
        state['notes'].append(f'non-filers keep their own business income, {float((w * sum(own.values())).sum()) / BN:,.1f} '
                              'bn, and take no share of the gap')
    # 4. The rest by PSZ's rule, pooled or by type.
    if sw['business_types'] == 'pooled':
        groups = [({k: parts[k] for k in ['sole_prop', 'farm', 'partnership']}, total['sole'] + total['partnership'],
                   misreported_in_gap['sole'] + misreported_in_gap['partnership'])]
    else:
        groups = [({k: parts[k] for k in ['sole_prop', 'farm']}, total['sole'], misreported_in_gap['sole']),
                  ({'partnership': parts['partnership']}, total['partnership'], misreported_in_gap['partnership'])]

    def by_gap_rule(group, amount):
        erased, kept = NI.losses_two_ways(group, amount, w, apart, 'proprietors')
        got = erased if sw['passthrough_losses'] == 'erase' else kept
        if list(group) == ['partnership'] and sw['partnership_income_split'] == 'psz_capital_and_labor':
            # PSZ's programs spread partnership income in two parts (psz_partnership_parts), not in proportion to
            # positive income. With losses kept, reported income stays and only the gap goes this way.
            capital, labor = psz_partnership_parts(df, w)
            f = float(base['psz_shares']['partnership_capital_share'])
            mix = (f * share(capital * ~apart, w, 'capital part of partnership income')
                   + (1 - f) * share(labor * ~apart, w, 'labor part of partnership income'))
            reported = parts['partnership'] * ~apart
            got = amount * mix if sw['passthrough_losses'] == 'erase' else reported + (amount - float((w * reported).sum())) * mix
        return got

    col = np.zeros(len(w))
    for group, amount, misreported in groups:
        got = by_gap_rule(group, amount)
        if misreported:
            # Under the blend, the misreported dollars left in the gap are counted as its last dollars: what the
            # gap rule gives with them less what it gives without them.
            add_piece(state, 'misreported income by the gap rule (PSZ)', got - by_gap_rule(group, amount - misreported))
        col = col + got
        add_piece(state, f'gap of {" and ".join(group)} spread by the gap rule (PSZ)',
                  got - sum(group.values()) * ~apart)
        reported = float((w * sum(group.values()) * ~apart).sum())
        state['notes'].append(f'proprietors {"+".join(group)}: reported {reported / BN:,.1f} bn, spread by the gap '
                              f'rule {amount / BN:,.1f} bn')
    return col + extra + fo['proprietors']


def scorp_rule(df, w, C, base, sw, fo, state, retained_share):
    """S corporation profits (BEA's prototype accounts).

    1. scorp_exempt_income = c_corporation_shareholders (AS appendix page 21, footnote 39): the part of the control
       that is neither reported income nor BEA's misreporting allowance (mostly excess depreciation) is spread like
       C corporation retained earnings, which is where AS's totals hold it.
    2. underreported_income at one of AS's values: the income missing from returns (AS's reporting gap, or BEA's
       allowance) goes by the audit stand-in (AS appendix page 19, footnote 33: S corporation reporting gaps are
       allocated like other pass-through underreporting). Under the blend, half of AS's reporting gap; the rest stays
       in the control.
    3. What is left of the control is spread by PSZ's rule with reported losses erased or kept.
    Under the overlay the Forbes records have their measured profit and take no part of the pieces of steps 1 and 2."""
    parts = {'scorp': NI.scorp_net(df)}
    total = C['scorp'] - float((w * fo['scorp']).sum())
    value = sw['underreported_income']
    a = WEIGHT_ON_AS[value]
    m = reporting_gaps(base, value)['scorp']
    # The misreported amount that stays with the gap rule: none under AS's values; under with_the_gap BEA's
    # allowance; under the blend half of AS's reporting gap, or, when exempt income is spread like retained
    # earnings, half of BEA's allowance, so that the blend is the average of the two values' columns.
    m_psz = reporting_gaps(base, 'with_the_gap')['scorp'] if sw['scorp_exempt_income'] == 'c_corporation_shareholders' else m
    extra = np.zeros(len(w))
    if sw['scorp_exempt_income'] == 'c_corporation_shareholders':
        reported = float((w * parts['scorp'] * ~fo['forbes']).sum())
        exempt = total - reported - (a * m + (1 - a) * m_psz)
        assert exempt >= 0, f'S corporations: reported income and misreporting exceed the control by {-exempt / BN:.1f} bn'
        total -= exempt
        retained_share = off_records_apart(retained_share, fo['forbes'], w, 'retained earnings off the records set apart')
        extra = extra + exempt * retained_share
        add_piece(state, 'S corporation exempt income like retained earnings (AS)', exempt * retained_share)
        state['notes'].append(f'S corporation exempt income spread like C corporation retained earnings: {exempt / BN:,.1f} bn')
    if a > 0:
        total -= a * m
        audit = audit_for_business(df, w, base, fo['forbes'])
        add_piece(state, 'misreported income by the audit stand-in (AS)', a * m * audit)
        extra = extra + a * m * audit

    def by_gap_rule(amount):
        erased, kept = NI.losses_two_ways(parts, amount, w, fo['forbes'], 'S corporations')
        return erased if sw['passthrough_losses'] == 'erase' else kept

    got = by_gap_rule(total)
    if 0 < a < 1:
        # The misreported dollars left in the gap, counted as its last dollars (as for proprietors).
        add_piece(state, 'misreported income by the gap rule (PSZ)', got - by_gap_rule(total - (1 - a) * m_psz))
    add_piece(state, 'gap of S corporations spread by the gap rule (PSZ)', got - parts['scorp'] * ~fo['forbes'])
    return got + extra + fo['scorp']


def rent_owner_rule(df, w, C, base, sw):
    """Rental income of owner-occupied homes.
    - home_equity (ours; close to PSZ, who use housing wealth net of mortgage interest): national_income.py's rule.
    - as_real_estate_taxes (AS appendix page 22; AS's SAS program, lines 5024-5026, 5122-5126, 5305-5307 and 5536).
      1. Non-filers: 5%, in proportion to their Social Security benefits.
      2. Filers, through 2017. Itemizers share the part of real estate taxes that returns deduct (81% in 2015, 87%
         in 2017; as_ownership.csv) in proportion to the real estate taxes on the record. Non-itemizing filers
         share the rest in proportion to positive fiscal income plus non-taxable Social Security, counted only
         above $40,000 (2015 dollars) for those under 65, which leaves likely renters out.
      3. Filers, from 2018, when the deduction was capped: the 95% is split among eight groups of filers ranked by
         AGI with AS's fixed shares, taken from 2017 (7% to the bottom half, 13% to the top 1%), and within a group
         in proportion to positive AGI. AS cut the groups on the tax-return file, before non-filers are added (SAS
         line 4407); dependent filers are left out, as AS leave them out."""
    if sw['imputed_rent'] == 'home_equity':
        return NI.rent_owner(df, w, C, base['ctx'])['ni_rent_owner']
    R = PAR['as_imputed_rent']
    filer = item(df, 'filer') == 1
    f_non = float(R['nonfiler_share'])
    to_nonfilers = f_non * share(item(df, 'gross_ss') * ~filer, w, 'Social Security of non-filers')
    if base['year'] >= int(R['group_shares_from']):
        agi = item(df, 'calc_agi')
        returns = (filer & ~base['dependent']).astype(float)
        to_filers = (1 - f_non) * group_shares(agi, returns, w, R['agi_group_upper'], R['agi_group_share'],
                                               positive(agi), 'imputed rent')
    else:
        f_tax = float(base['as_ownership']['imputed_rent_share_by_deducted_taxes'])
        itemizer = filer & (item(df, 'calc_itemizing') == 1)
        k = base['ctx']['wage_base'] / float(S['payroll']['wage_base'][str(R['dollar_year'])])
        income = positive(base['fiscal'] + item(df, 'gross_ss') - item(df, 'ss_taxable'))
        income = np.where(item(df, 'age1') < 65, positive(income - k * float(R['renter_floor'])), income)
        others = filer & ~itemizer & ~base['dependent']
        to_filers = (f_tax * share(item(df, 'salt_prop') * itemizer, w, 'real estate taxes of itemizers')
                     + (1 - f_tax - f_non) * share(income * others, w, 'income of non-itemizing filers'))
    return C['rent_owner'] * (to_filers + to_nonfilers)


def psz_other_wealth(df, base):
    """The wealth of a record that is not C corporation equity, as PSZ's programs would capitalize it from the
    record's income: interest over PSZ's fixed-income yield plus positive S corporation income over PSZ's S
    corporation yield (psz_owner_and_partnership_shares.csv; PSZ 2022 appendix workbook I, sheet ParametersStata).
    PSZ's other classes (homes, pensions, unincorporated business, debts) are left out; they are small for the 400
    richest, whose partnership income is negative in total."""
    P = base['psz_shares']
    return ((item(df, 'txbl_int') + item(df, 'exempt_int')) / float(P['fixed_income_yield'])
            + positive(NI.scorp_net(df)) / float(P['scorp_yield']))


def forbes_amounts(df, w, sw, fo, base, cc, household_dollars, kind):
    """The dollars of a household corporate amount that go to the Forbes records before the rest is spread, and the
    records set apart.
    - bsyz_overlay (ours): the overlay's dollars (kind names the overlay's column).
    - psz_forbes_wealth (PSZ update log pages 6-7; PSZ's programs, build_usdina.do lines 916-997). PSZ find the 400
      richest units, put the whole gap between the Forbes 400's wealth and the wealth their income capitalizes to
      into their C corporation equity, and scale everyone else's C corporation equity down so the total is
      unchanged. Here, in three steps.
      1. Each of the 400 richest records on the Forbes list has C corporation equity equal to its net worth less
         its other wealth (psz_other_wealth), and never less than the corporate equity it holds in the file. Its
         private business wealth is then C corporation equity, as in PSZ, where it is part of the gap.
      2. The 400 take the share that this equity is of all household corporate equity in the file.
      3. The other Forbes records of the file (605 in all in 2019) follow the general rules.
    - psz_forbes_wealth_psz_totals: step 2 with PSZ's own totals: PSZ's Forbes 400 wealth less the 400's other
      wealth in the file, over PSZ's household C corporation equity. Within the 400 as in step 1. Only for the
      years of PSZ's totals.
    - psz_forbes_public_stock (the builds before the final review): the 400 take the share that the corporate
      equity they hold in the file is of all household corporate equity. It leaves out their private business.
    - none (AS): no record is set apart."""
    value = sw['top_tail_forbes']
    if value == 'bsyz_overlay':
        return fo[kind], fo['forbes']
    if value == 'none':
        return np.zeros(len(w)), np.zeros(len(w), bool)
    public, private_c = NI.household_equity(df, cc, np.zeros(len(w), bool))
    holdings = public + private_c
    all_holdings = float((w * holdings).sum())
    forbes = base['forbes_400']
    if value == 'psz_forbes_public_stock':
        return household_dollars * holdings * forbes / all_holdings, forbes
    equity = np.where(forbes, np.maximum(item(df, 'net_worth') - psz_other_wealth(df, base), holdings), 0.0)
    of_the_400 = float((w * equity).sum())
    if value == 'psz_forbes_wealth':
        part = of_the_400 / all_holdings
    else:
        assert value == 'psz_forbes_wealth_psz_totals', value
        table_years = pd.read_csv(os.path.join(NI.RES, SW['tables']['psz_shares']))['year']
        assert base['year'] <= int(table_years.max()), 'PSZ\'s totals end before this year; use psz_forbes_wealth'
        other = float((w * forbes * item(df, 'net_worth')).sum()) - of_the_400
        part = ((float(base['psz_shares']['top400_wealth_bn']) * BN - other)
                / (float(base['psz_shares']['household_c_equity_bn']) * BN))
    assert 0 < part < 1, f'the 400 richest would take {part:.3f} of household corporate income'
    return household_dollars * part * equity / of_the_400, forbes


def tax_on_shareholders(retained, w, C, fo):
    """The corporate tax under PSZ's incidence: all of it on owners of C corporation equity, with the record shares
    of retained earnings. When the Forbes overlay is on, the Forbes records keep the overlay's measured tax, and the
    rest of the tax goes to the retained earnings that the overlay did not set (the other households', retirement
    plans' and nonprofits' parts), in proportion. With the overlay off this is the tax times each record's share
    of retained earnings."""
    total = sum(C[r] for r in NI.CORP_TAX_ROWS)
    rest_tax = total - float((w * fo['corp_tax']).sum())
    rest_retained = C['retained_c'] - float((w * fo['retained_c']).sum())
    assert rest_tax > 0 and rest_retained > 0, 'the Forbes records take all of the corporate tax or retained earnings'
    return rest_tax * (retained - fo['retained_c']) / rest_retained + fo['corp_tax']


def corporate_rules(df, w, C, base, sw, fo, cc, O, R, state):
    """Dividends, retained earnings and the corporate tax of C corporations.

    Each is split among owners: retirement plans (by the retirement shares R), nonprofits and government, and
    households. Returns the three columns without the nonprofit part, and the nonprofit
    dollars of each, which the caller spreads.
    1. Retained earnings: the household part by the switch retained_earnings_owners (household_equity_shares), after
       the Forbes records' dollars (forbes_amounts).
    2. Dividends, switch household_dividends. reported_dividends: the household part by reported dividends (Forbes
       records keep their own under the overlay). holdings: the household part in proportion to stock held (the
       holdings shares of retained earnings; John's wealth version of 20 November 2026). psz_equity_standin (PSZ's programs, build_usdina.do line 1603):
       the household part with the same record shares as households' retained earnings, because PSZ spread all of
       households' C corporation income by one stand-in for equity wealth. With fiduciary_retained_income =
       as_by_trust_income, the dividends that trusts and estates keep are taken out of the household part and
       spread by the trust and estate income on returns (AS 2024, page 2200).
    3. The corporate tax, switch corporate_tax_incidence.
       - as_wages_and_capital (ours, decision 6; AS 2024 page 2197): a quarter by wages; three quarters among
         household equity, household bonds (by taxable interest), retirement plans, and nonprofits, with the parts
         of the switch corporate_tax_capital_split; household equity by the switch corporate_tax_household_equity
         (ours: AS's dividends and gains; or holdings).
       - psz_shareholders (PSZ update log page 10): all of it with the same record shares as retained earnings
         (tax_on_shareholders; under the overlay the Forbes records keep the overlay's tax)."""
    n = len(w)
    out, np_dollars = {}, {}
    # 1. Retained earnings.
    total = C['retained_c']
    amount, apart = forbes_amounts(df, w, sw, fo, base, cc, O['household'] * total, 'retained_c')
    household = O['household'] * total - float((w * amount).sum())
    assert household > 0, 'retained earnings: the Forbes records take more than the household part'
    of_households = household * household_equity_shares(df, w, sw['retained_earnings_owners'], cc, apart) + amount
    add_piece(state, 'retained earnings, households\' part', of_households)
    add_piece(state, 'retained earnings, retirement plans\' part', O['retirement'] * total * R['equity'])
    retained = O['retirement'] * total * R['equity'] + of_households
    np_dollars['retained_c'] = O['nonprofit'] * total
    # 2. Dividends.
    total = C['dividends_c']
    apart = fo['forbes']
    household = O['household'] * total - float((w * fo['dividends_c']).sum())
    kept_by_trusts = np.zeros(n)
    if sw['fiduciary_retained_income'] == 'as_by_trust_income':
        f = base['amounts']['fiduciary_undistributed_dividends']
        household -= f
        kept_by_trusts = f * share(item(df, 'estate'), w, 'trust and estate income')
    if sw['household_dividends'] == 'reported_dividends':
        by_households = share(item(df, 'dividends') * ~apart, w, 'dividends')
    elif sw['household_dividends'] == 'holdings':
        # John's decision of 20 November 2026 for the wealth version: the household part in proportion to stock
        # held, the same holdings shares as retained_earnings_owners = holdings.
        by_households = household_equity_shares(df, w, 'holdings', cc, apart)
    else:
        # Under the overlay the Forbes records keep their drawn dividends, as under the other value.
        by_households = share(of_households * ~apart, w, 'households\' retained earnings')
    add_piece(state, 'dividends, households\' part', household * by_households + fo['dividends_c'] + kept_by_trusts)
    out['dividends_c'] = (O['retirement'] * total * R['equity'] + household * by_households + fo['dividends_c']
                          + kept_by_trusts)
    np_dollars['dividends_c'] = O['nonprofit'] * total
    out['retained_c'] = retained
    # 3. The corporate tax.
    total = sum(C[r] for r in NI.CORP_TAX_ROWS)
    if sw['corporate_tax_incidence'] == 'psz_shareholders':
        # The tax on the retained earnings built so far. The caller adds the nonprofits' part to retained earnings
        # and then sets the tax again on the whole column.
        out['corp_tax'] = tax_on_shareholders(out['retained_c'], w, C, fo)
        np_dollars['corp_tax'] = total - float((w * out['corp_tax']).sum())
        return out, np_dollars
    T = S['ownership']['corp_tax']
    capital = (1 - float(T['wage_share'])) * total
    if sw['corporate_tax_capital_split'] == 'owner_shares_bond_9pct':
        bonds = float(T['household_bond_share']) * O['household']
        parts = {'equity': O['household'] - bonds, 'bonds': bonds, 'retirement': O['retirement'],
                 'nonprofit': O['nonprofit']}
    else:
        # AS's four shares as their program reads them: household equity, household bonds and retirement plans from
        # sheet C13, nonprofits and government from sheet C12 (the inputs Fcp, Fdt, Frt and FracNPGv, which sum to
        # one after rounding; they are scaled here to sum to exactly one).
        a = base['as_ownership']
        parts = {'equity': float(a['corp_tax_household_equity']), 'bonds': float(a['corp_tax_household_bonds']),
                 'retirement': float(a['corp_tax_retirement']), 'nonprofit': float(a['equity_nonprofit'])}
        scale = sum(parts.values())
        assert abs(scale - 1) < 2e-3, scale
        parts = {k: v / scale for k, v in parts.items()}
    col = spread(float(T['wage_share']) * total, base['ctx']['pay'].sum(1), w, 'corporate tax: wages')
    col = col + parts['retirement'] * capital * R['equity_as']
    col = col + spread(parts['bonds'] * capital, item(df, 'txbl_int'), w, 'corporate tax: bonds')
    amount, apart = forbes_amounts(df, w, sw, fo, base, cc, parts['equity'] * capital, 'corp_tax')
    equity = parts['equity'] * capital - float((w * amount).sum())
    assert equity > 0, 'corporate tax: the Forbes records take more than the household equity part'
    of_household_equity = equity * household_equity_shares(df, w, sw['corporate_tax_household_equity'], cc, apart) + amount
    add_piece(state, 'corporate tax, household equity part', of_household_equity)
    col = col + of_household_equity
    out['corp_tax'] = col
    np_dollars['corp_tax'] = parts['nonprofit'] * capital
    return out, np_dollars


def interest_rule(df, w, C, ctx, sw, view, R, base, state):
    """Net interest.
    - psz_received_less_paid (ours, PSZ): national_income.py's rule: interest received, less government interest in
      proportion to post-tax income, less consumer interest by consumer debts.
    - as_reported_retirement_nonprofit (AS): taxable and tax-exempt interest as reported (AS's workbook sheet C4:
      household interest of $226 billion in 2019, the amount on returns). The rest of the control is the interest
      of retirement plans and of nonprofits and government, which AS add in two steps (appendix page 24):
      retirement plans' by the retirement shares, nonprofits' and government's half per person and half by wages.
      AS's amount for the second is a residual (workbook sheet C10, "Non-profit/govt. remaining income"). Here the
      rest is split between the two in proportion to AS's shares of capital held by retirement plans and by
      nonprofits and government (as_ownership.csv; 58.3% and 6.5% in 2019, so 90% and 10% of the rest).
    - as_reported_and_retirement: the same with all of the rest by the retirement shares (the first build)."""
    if sw['interest_flows'] == 'psz_received_less_paid':
        return NI.interest(df, w, C, ctx, view)['ni_interest']
    reported = item(df, 'txbl_int') + item(df, 'exempt_int')
    on_returns = float((w * reported).sum())
    if on_returns >= C['interest']:
        return reported * C['interest'] / on_returns
    rest = C['interest'] - on_returns
    if sw['interest_flows'] == 'as_reported_and_retirement':
        to_rest = rest * R['other']
    else:
        a = base['as_ownership']
        f = float(a['equity_nonprofit']) / (float(a['corp_tax_retirement']) + float(a['equity_nonprofit']))
        to_rest = rest * ((1 - f) * R['other'] + f * base['nonprofit_as'])
        state['notes'].append(f'net interest: {on_returns / BN:,.1f} bn as reported, {(1 - f) * rest / BN:,.1f} bn by '
                              f'the retirement shares, {f * rest / BN:,.1f} bn half per person and half by wages')
    add_piece(state, 'net interest not on returns (AS)', to_rest)
    return reported + to_rest


def other_items_rule(df, w, C, base, sw, view):
    """Net dividends received by government, and business transfers plus the surplus of government enterprises.
    - mixed (ours) and psz_in_proportion_to_income (PSZ 2026 page 18): in proportion to positive factor income.
    - as_transfers_with_sales_taxes (AS's SAS program, lines 5133-5135): business transfers (NIPA Table 1.12
      line 21) with sales taxes, in proportion to disposable income less saving; the Federal Reserve's payments to
      the Treasury by the absolute value of fiscal income; the rest half per person and half by wages.
    - as_persons_and_wages (AS's appendix text, pages 24-25): as the last value, with business transfers also half
      per person and half by wages."""
    value = sw['nonprofit_and_small_items']
    if value not in ('as_persons_and_wages', 'as_transfers_with_sales_taxes'):
        got = NI.other_items(df, w, C, base['ctx'], view)
        return got['ni_dividends_gov'], got['ni_other']
    fed = base['ctx']['memo']['dividends_fed_reserve_to_treasury']
    assert 0 <= fed <= C['dividends_gov']
    rule = base['nonprofit_as']
    dividends_gov = (C['dividends_gov'] - fed) * rule + fed * share(np.abs(base['fiscal']), w, 'fiscal income')
    if value == 'as_persons_and_wages':
        return dividends_gov, C['other'] * rule
    transfers = base['amounts']['business_transfers']
    return dividends_gov, transfers * as_spending_shares(df, w, base) + (C['other'] - transfers) * rule


def as_spending_shares(df, w, base):
    """Record shares of AS's disposable income less saving (as_disposable_income_less_saving), built once a year: it
    depends on no switch."""
    return lazy(base, 'as_spending', lambda: share(as_disposable_income_less_saving(df, w, base, base['cols']), w,
                                                   'disposable income less saving'))


def as_disposable_income_less_saving(df, w, base, cols):
    """AS's base for taxes on production other than property taxes: disposable income less saving, as their SAS
    program builds it (lines 4822-4833).

    1. Disposable income is income on the return without realized gains (Schedule D gains, capital gain
       distributions and other gains: AS's CGSD, CGDS and CGOTH), plus Social Security and unemployment benefits
       and the employer's payroll tax, less the federal income tax, payroll taxes and real estate taxes, never
       below zero. (AS also take out state income taxes, which the file does not have.)
    2. Saving is taken out by comparing disposable income with four dollar cut-offs that AS's program states for
       each year (2019: $136,000, $200,000, $500,000 and $1,780,000): 10% up to the first, 24% up to the second,
       37% up to the third, 51% above it, and above the fourth a further 80% of what is left.
    3. Filers in the bottom half of filers by AGI save a further 5%. Dependent filers are not counted among the
       filers, as AS leave them out.
    A year after the last one with stated cut-offs uses that year's, moved with the Social Security wage base."""
    G = PAR['as_saving']
    disposable = positive(base['fiscal'] - item(df, 'capital_gains') - item(df, 'kg_dist') - item(df, 'other_gains')
                          + item(df, 'gross_ss') + item(df, 'ui')
                          + cols['ni_employer_payroll_tax'] - item(df, 'calc_liab_iit_net') - item(df, 'calc_liab_pr')
                          - item(df, 'salt_prop'))
    last = max(int(y) for y in G['cut_offs'])
    year = min(base['year'], last)
    k = base['ctx']['wage_base'] / NI.wage_base(year, base['ctx']['run'])
    cuts = [k * float(c) for c in G['cut_offs'][str(year)]]
    kept = np.full(len(w), 1 - float(G['saving_rate'][0]))
    for cut, r in zip(cuts[:3], G['saving_rate'][1:]):
        kept = np.where(disposable > cut, 1 - float(r), kept)
    kept = np.where(disposable > cuts[3], kept * (1 - float(G['top_group_further_rate'])), kept)
    filer = (item(df, 'filer') == 1) & ~base['dependent']
    agi = item(df, 'calc_agi')
    median_agi = float(common.wquantile(agi[filer], w[filer], [0.5])[0])
    kept = np.where(filer & (agi < median_agi), kept * (1 - float(G['bottom_half_filers_further_rate'])), kept)
    return disposable * kept


def production_tax_rule(df, w, C, base, sw, view, cols, cc, R, type_capital, state):
    """Taxes on production and imports less subsidies, in four pieces. Returns the income column (all governments,
    net of subsidies) and the federal taxes on production (before subsidies) with the same record shares, which an
    effective tax rate on federal taxes counts as tax paid.

    1. Taxes on products (sales and excise taxes, customs duties), switch consumption_taxes.
       - factor_income (ours; PSZ since 2022, update log page 2): in proportion to factor income.
       - as_saving_rates (AS 2024 page 2200, appendix page 24; AS's SAS program, lines 4822-4833): in proportion to
         disposable income less saving, as AS's program builds them (as_disposable_income_less_saving).
       - cex_consumption: in proportion to the consumption drawn from the CEX.
    2. Property taxes, switch property_taxes.
       - factor_income (ours): in proportion to factor income.
       - psz_capital_and_homes (PSZ 2018 pages 563 and 570; update log page 9): the part on owner-occupied homes by
         home value, the rest by business capital income (S and C corporation income, tenant rents, and PSZ's
         capital share of proprietors' income).
       - as_capital_and_imputed_rent (AS appendix pages 15 and 22): the housing sector's taxes (NIPA Table 7.4.5
         line 15, owner- and tenant-occupied together, as in AS's workbook sheet C10) like imputed rent; the rest
         among household equity, household bonds, retirement plans, pass-through assets and nonprofits with AS's
         shares of business capital.
    3. The other taxes on production (licenses, severance taxes and the like): with the taxes on products under
       as_saving_rates, because AS spread all taxes on production other than property taxes that way (workbook
       sheet C10, "Remaining indirect taxes": NIPA Table 1.12 line 19 less Table 3.3 line 8); in proportion to
       factor income otherwise.
    4. Subsidies (a negative amount), switch subsidies: in proportion to factor income (ours, PSZ); with sales
       taxes, in proportion to disposable income less saving (AS's SAS program, line 5133, which nets subsidies and
       business transfers against the other indirect taxes); or half per person and half by wages (AS's appendix
       text, page 24)."""
    ctx = base['ctx']
    A = base['amounts']
    factor = NI.market_income(view) + cols['dividends_gov'] + cols['other']
    s_factor = share(positive(factor), w, 'production taxes by factor income')
    products = ctx['products']['federal'] + ctx['products']['state']
    value = sw['consumption_taxes']
    s_other = s_factor
    if value == 'factor_income':
        s_products = s_factor
    elif value == 'cex_consumption':
        s_products = share(item(df, 'total_consumption'), w, 'consumption')
    else:
        s_products = s_other = as_spending_shares(df, w, base)
    value = sw['property_taxes']
    homes = A['property_tax_housing_sector' if value == 'as_capital_and_imputed_rent' else 'property_tax_owner_occupied']
    business = A['property_tax_total'] - homes
    if value == 'factor_income':
        property_taxes = (homes + business) * s_factor
    elif value == 'psz_capital_and_homes':
        capital = positive(cols['scorp'] + cols['dividends_c'] + cols['retained_c'] + cols['corp_tax']
                           + cols['rent_tenant'] + type_capital * cols['proprietors'])
        property_taxes = (homes * share(positive(item(df, 'value.primary_home')), w, 'home value')
                          + business * share(capital, w, 'business capital income'))
    else:
        a = base['as_ownership']
        parts = business_parts(df)
        nobody = np.zeros(len(w), bool)
        holders = {'household_equity': household_equity_shares(df, w, 'as_dividends_and_gains', cc, nobody),
                   'household_bonds': share(item(df, 'txbl_int'), w, 'bonds'), 'retirement': R['equity'],
                   'passthrough': share(sum(np.abs(v) for v in parts.values()), w, 'pass-through income'),
                   'nonprofit': base['nonprofit_as']}
        scale = sum(float(a['property_tax_' + k]) for k in holders)
        assert abs(scale - 1) < 1e-4, scale
        by_capital = sum(float(a['property_tax_' + k]) / scale * v for k, v in holders.items())
        property_taxes = homes * cols['rent_owner'] / C['rent_owner'] + business * by_capital
    federal, state_local = C['production_tax_federal'], C['production_tax_state']
    other = federal + state_local - products - homes - business
    s_subsidies = {'factor_income': s_factor, 'as_persons_and_wages': base['nonprofit_as'],
                   'as_with_sales_taxes': as_spending_shares(df, w, base)}[sw['subsidies']]
    add_piece(state, 'taxes on products', products * s_products)
    add_piece(state, 'property taxes', property_taxes)
    add_piece(state, 'subsidies', C['subsidies'] * s_subsidies)
    column = products * s_products + property_taxes + other * s_other + C['subsidies'] * s_subsidies
    # Property taxes are state and local, so the federal taxes are federal taxes on products and federal other taxes.
    federal_tax = ctx['products']['federal'] * s_products + (federal - ctx['products']['federal']) * s_other
    return column, federal_tax


def federal_corporate_tax(col, w, C, fo, sw):
    """The federal part of a corporate tax column (national_income.py, corp_tax_by_government). With the overlay on,
    the Forbes records' tax is the overlay's under either incidence, and the overlay's split between the United
    States and abroad is kept; with it off every record's tax is split in proportion to the three control rows."""
    overlay = sw['top_tail_forbes'] == 'bsyz_overlay'
    return NI.corp_tax_by_government(col, w, C, fo if overlay else None)['federal']


# ---- One allocation ----

def allocate(df, base, sw, pieces=None, taxes=None):
    """Every column of national income for one set of switch values. Returns the columns (COMPONENT_CONTROLS, then
    the pension and social insurance flows that the switches keep) and the notes. If a dictionary is passed as
    pieces, the named pieces of the columns (add_piece) are put in it. If a dictionary is passed as taxes, the three
    columns that a federal effective tax rate needs beside the income columns are put in it (TAX_COLUMNS): the
    federal part of the corporate tax and the federal taxes on production, each spread by the same rule as the
    income column it is part of, and the Social Security contributions that pre-tax income takes out (zero when
    social insurance is left out of pre-tax income, because the contributions are then still in income)."""
    w, C, year = base['w'], base['C'], base['year']
    n = len(w)
    state = {'notes': [], 'pieces': {} if pieces is None else pieces}
    ctx = dict(base['ctx'], notes=state['notes'])
    cc = base['cc_by_wealth'] if sw['private_ccorp_share'] == 'by_net_worth_group' else np.zeros(n)
    # The overlay's split of the Forbes records' private profit between C corporations and pass-throughs is part
    # of the overlay's measurement, so it uses the C corporation share by net worth group whatever the switch
    # private_ccorp_share says about the other records.
    fo = (lazy(base, 'overlay', lambda: NI.forbes_overlay(df, base['cc_by_wealth'], base['forbes_scale']))
          if sw['top_tail_forbes'] == 'bsyz_overlay' else no_overlay(n))
    O = owner_shares(year, sw['corporate_owner_shares'], base)
    R = retirement_shares(df, w, sw['retirement_income'], base)
    ctx.update(forbes=fo, ownership=O, retirement=R)
    cols = {}
    # 1. Compensation of employees. Under AS's rule (switch employer_insurance_and_fsa) the employer's other
    #    insurance (life insurance, workers' compensation) and flexible spending account contributions follow the
    #    record shares of employer health insurance (AS appendix pages 22-24).
    health = employer_health_rule(df, w, C, base, sw)
    health_shares = health / C['employer_health']
    cols['wages'] = wages_rule(df, w, C, base, sw, state, health_shares)
    cols['employer_health'] = health
    for k in ['employer_pension', 'employer_other_insurance', 'employer_payroll_tax']:
        cols[k] = base['cols']['ni_' + k]
    if sw['employer_insurance_and_fsa'] == 'as_like_health_insurance':
        cols['employer_other_insurance'] = C['employer_other_insurance'] * health_shares
    # 2. Corporate income without the nonprofits' part, and the business and rental columns that do not need it.
    neutral = sw['nonprofit_and_small_items'] == 'psz_in_proportion_to_income'
    corporate, np_dollars = corporate_rules(df, w, C, base, sw, fo, cc, O, R, state)
    cols['proprietors'] = proprietors_rule(df, w, C, base, sw, fo, state)
    cols['rent_owner'] = rent_owner_rule(df, w, C, base, sw)
    # Tenant rents: under AS's reporting gaps, the gap in rents goes by the audit stand-in and the rest of the
    # control by national_income.py's rule.
    # Under the blend, half of the gap in rents goes by the audit stand-in and half stays with the rest of the control.
    a = WEIGHT_ON_AS[sw['underreported_income']]
    rent_gap = reporting_gaps(base, sw['underreported_income'])['rents'] if a > 0 else 0.0

    def tenant_rents(control):
        return NI.rent_tenant(df, w, dict(C, rent_tenant=control), ctx)['ni_rent_tenant_' + sw['passthrough_losses']]

    cols['rent_tenant'] = tenant_rents(C['rent_tenant'] - a * rent_gap)
    if rent_gap:
        audit = audit_for_business(df, w, base, fo['forbes'])
        add_piece(state, 'misreported income by the audit stand-in (AS)', a * rent_gap * audit)
        if a < 1:
            add_piece(state, 'misreported income by the gap rule (PSZ)',
                      cols['rent_tenant'] - tenant_rents(C['rent_tenant'] - rent_gap))
        cols['rent_tenant'] = cols['rent_tenant'] + a * rent_gap * audit
    # 3. The nonprofits' part of corporate income. AS's rule (also ours): half per person, half by wages. PSZ's:
    #    in proportion to income, here the positive income built so far (compensation, proprietors' and rental
    #    income, reported S corporation income, and corporate income without the nonprofits' part).
    if neutral:
        so_far = (sum(cols.values()) + sum(corporate.values())
                  + positive(NI.scorp_net(df)))
        nonprofit = share(positive(so_far), w, 'income so far')
    else:
        nonprofit = base['nonprofit_as']
    if sw['corporate_tax_incidence'] == 'psz_shareholders':
        # The tax follows retained earnings, nonprofits' part included, so retained earnings are completed first.
        corporate['retained_c'] = corporate['retained_c'] + np_dollars['retained_c'] * nonprofit
        corporate['dividends_c'] = corporate['dividends_c'] + np_dollars['dividends_c'] * nonprofit
        corporate['corp_tax'] = tax_on_shareholders(corporate['retained_c'], w, C, fo)
    else:
        for k in corporate:
            corporate[k] = corporate[k] + np_dollars[k] * nonprofit
    cols.update(corporate)
    cols['scorp'] = scorp_rule(df, w, C, base, sw, fo, state, cols['retained_c'] / C['retained_c'])
    # 4. Interest, the small items and production taxes, which are spread over the income built so far.
    #    national_income.py's functions read the columns under its own names; view gives them those names.
    view = {'ni_' + k: v for k, v in cols.items()}
    view['ni_proprietors_erase'], view['ni_scorp_erase'] = cols['proprietors'], cols['scorp']
    view['ni_rent_tenant_erase'] = cols['rent_tenant']
    cols['interest'] = view['ni_interest'] = interest_rule(df, w, C, ctx, sw, view, R, base, state)
    cols['dividends_gov'], cols['other'] = other_items_rule(df, w, C, base, sw, view)
    view['ni_dividends_gov'], view['ni_other'] = cols['dividends_gov'], cols['other']
    parts = business_parts(df)
    T = PAR['business_types']
    pos_p, pos_s = positive(parts['partnership']), positive(parts['sole_prop']) + positive(parts['farm'])
    type_capital = np.divide(float(T['psz_capital_share_partnership']) * pos_p + float(T['psz_capital_share_sole']) * pos_s,
                             pos_p + pos_s, out=np.zeros(n), where=(pos_p + pos_s) > 0)
    cols['production_tax_net'], federal_production_tax = production_tax_rule(df, w, C, base, sw, view, cols, cc, R,
                                                                             type_capital, state)
    # 5. Pensions and social insurance (national_income.py's pension_identity builds every version).
    flows = NI.pension_identity(df, w, C, ctx, view)
    cols['pension_contrib'] = flows['ni_pension_contrib']
    if sw['private_pension_surplus'] == 'by_compensation':
        cols['pension_benefits'], cols['pension_surplus'] = flows['ni_pension_benefits'], flows['ni_pension_surplus']
    elif sw['private_pension_surplus'] == 'psz_by_compensation':
        # PSZ's programs count taxable IRA withdrawals with taxable pensions in the base that benefits are spread
        # over (build_small.do lines 148 and 958; build_usdina.do lines 1912-1925), and non-taxable pensions at a
        # weight that makes them one sixth of that in total. The national total of benefits is national_income.py's.
        taxable = item(df, 'txbl_pens_dist') + item(df, 'txbl_ira_dist')
        nontaxable = item(df, 'nontxbl_pens_dist')
        lam = float(S['pensions']['nontaxable_weight']) * float((w * taxable).sum()) / float((w * nontaxable).sum())
        cols['pension_benefits'] = spread(float((w * flows['ni_pension_benefits']).sum()), taxable + lam * nontaxable,
                                          w, 'pension benefits, PSZ\'s base')
        cols['pension_surplus'] = flows['ni_pension_surplus']
    else:
        cols['pension_benefits'], cols['pension_surplus'] = flows['ni_pension_benefits_as'], flows['ni_pension_surplus_as']
    if sw['social_insurance_in_pretax'] == 'benefits_in':
        for k in SOCIAL_INSURANCE_FLOWS:
            cols[k] = flows['ni_' + k]
    cols['pretax'] = sum(cols.values())
    if taxes is not None:
        taxes['tax_corp_federal'] = federal_corporate_tax(cols['corp_tax'], w, C, fo, sw)
        taxes['tax_production_federal'] = federal_production_tax
        taxes['payroll_addback'] = flows['ni_payroll_addback'] if 'si_contrib' in cols else np.zeros(n)
    return cols, state['notes']


def checks(cols, base, year):
    """The stops of national_income.py for one allocation: each component against its control to the dollar, the
    pension and the social insurance flows against zero, the total against national income, no missing value."""
    w, C = base['w'], base['C']
    tol = float(S['checks']['dollars'])
    rows = []
    for name, controls in COMPONENT_CONTROLS.items():
        rows.append((name, sum(C[c] for c in controls), float((w * cols[name]).sum())))
    rows.append(('pension flows', 0.0, float(sum((w * cols[k]).sum() for k in PENSION_FLOWS))))
    if 'si_contrib' in cols:
        rows.append(('social insurance flows', 0.0, float(sum((w * cols[k]).sum() for k in SOCIAL_INSURANCE_FLOWS))))
    rows.append(('pretax', sum(C.values()), float((w * cols['pretax']).sum())))
    table = pd.DataFrame(rows, columns=['column', 'control', 'file'])
    table.insert(0, 'year', year)
    table['difference_dollars'] = table['file'] - table['control']
    table['ok'] = table['difference_dollars'].abs() <= tol
    for k, v in cols.items():
        assert np.isfinite(v).all(), f'{k}: a missing value'
    bad = table[~table['ok']]
    assert bad.empty, 'controls missed:\n' + bad.to_string()
    return table


def check_taxes(taxes, base):
    """The stops for the tax columns: the federal corporate tax and the federal taxes on production each sum to
    their control row to the dollar, and no value is missing."""
    w, C = base['w'], base['C']
    tol = float(S['checks']['dollars'])
    for name, control in [('tax_corp_federal', 'corp_tax_federal'), ('tax_production_federal', 'production_tax_federal')]:
        miss = float((w * taxes[name]).sum()) - C[control]
        assert abs(miss) <= tol, f'{name} misses {control} by {miss:,.2f} dollars'
    for k, v in taxes.items():
        assert np.isfinite(v).all(), f'{k}: a missing value'


def compare_with_program(cols, legacy, taxes=None):
    """The check that the switch rules at the values of the preset ours give national_income.py's own columns, on
    every record, the three tax columns included when they are passed. A difference above a billionth of the
    column's size (and a hundredth of a cent) stops the run. Returns the largest difference per column, in
    dollars."""
    names = {'wages': 'ni_wages', 'employer_health': 'ni_employer_health', 'employer_pension': 'ni_employer_pension',
             'employer_other_insurance': 'ni_employer_other_insurance',
             'employer_payroll_tax': 'ni_employer_payroll_tax', 'proprietors': 'ni_proprietors_erase',
             'scorp': 'ni_scorp_erase', 'rent_owner': 'ni_rent_owner', 'rent_tenant': 'ni_rent_tenant_erase',
             'dividends_c': 'ni_dividends_c', 'dividends_gov': 'ni_dividends_gov', 'retained_c': 'ni_retained_c',
             'corp_tax': 'ni_corp_tax', 'interest': 'ni_interest', 'other': 'ni_other',
             'production_tax_net': 'ni_production_tax_factor', 'pretax': 'ni_pretax'}
    names.update({k: 'ni_' + k for k in PENSION_FLOWS + SOCIAL_INSURANCE_FLOWS})
    values = dict(cols)
    if taxes is not None:
        values.update(taxes)
        names.update({'tax_corp_federal': 'tax_corp_federal', 'tax_production_federal': 'tax_production_federal_factor',
                      'payroll_addback': 'ni_payroll_addback'})
    worst = {}
    for mine, theirs in names.items():
        a, b = values[mine], np.asarray(legacy[theirs], float)
        gap = np.abs(a - b)
        worst[theirs] = float(gap.max())
        assert (gap <= 1e-9 * np.abs(b) + 1e-4).all(), \
            f'{theirs}: the switch rules at the ours values differ from national_income.py by up to {gap.max()}'
    return worst


# ---- Running a year ----

def load_year(run, year):
    df = pd.read_parquet(NI.FOLDER_FILE.format(run=run, year=year), columns=READ)
    C, published, memo, kind = NI.control_totals(year)
    return df, C, published, memo, kind


def run_year(run, year, out, specs):
    """Writes one folder per preset under <out>/<year>/: the file of columns, the table of checks and the notes."""
    t0 = time.time()
    df, C, published, memo, kind = load_year(run, year)
    base = year_base(df, year, C, memo, run)
    for spec in specs:
        sw = preset(spec)
        folder = os.path.join(out, str(year), spec.replace('+', '__').replace('=', '-'))
        os.makedirs(folder, exist_ok=True)
        taxes = {}
        cols, notes = allocate(df, base, sw, taxes=taxes)
        table = checks(cols, base, year)
        check_taxes(taxes, base)
        if spec == 'ours':
            # The preset ours writes national_income.py's own file, with every column it has, after checking that
            # the switch rules give the same columns.
            legacy, legacy_ctx = NI.build(df, year, C, memo, run)
            NI.checks(legacy, base['w'], C, published, year, legacy_ctx['products'])
            worst = compare_with_program(cols, legacy, taxes)
            say(f'{year} ours: the switch rules match national_income.py; largest difference on a record '
                f'${max(worst.values()):.6f}')
            result = pd.concat([df[NI.CARRIED].reset_index(drop=True), pd.DataFrame(legacy)], axis=1)
        else:
            result = pd.concat([df[NI.CARRIED].reset_index(drop=True),
                                pd.DataFrame({'ni_' + k: v for k, v in cols.items()}),
                                pd.DataFrame({TAX_COLUMNS[k]: v for k, v in taxes.items()})], axis=1)
        result.insert(0, 'year', year)
        result.to_parquet(os.path.join(folder, f'ni_{year}.parquet'), index=False)
        table.to_csv(os.path.join(folder, f'checks_{year}.csv'), index=False)
        with open(os.path.join(folder, f'notes_{year}.md'), 'w') as f:
            f.write(f'# {year}, preset {spec}\n\nControl totals: {kind}.\n\n## Switch values\n\n')
            f.write('\n'.join(f'- {k}: {v}' for k, v in sw.items()) + '\n\n## Notes\n\n')
            f.write('\n'.join(f'- {x}' for x in notes) + '\n')
        say(f'{year} {spec}: every check passed; written to {folder}')
    say(f'{year}: {len(specs)} presets in {time.time() - t0:.0f} s')


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('--run', required=True, help='the folder of finished years')
    ap.add_argument('--out', required=True, help='the output folder; each preset goes in <out>/<year>/<preset>/')
    ap.add_argument('--years', required=True, help='years, comma-separated, or a range such as 2015-2019')
    ap.add_argument('--presets', default='ours,psz,as', help='presets, comma-separated; a preset can carry changes, '
                                                             'as in psz+passthrough_losses=keep')
    a = ap.parse_args()
    check_settings()
    years = []
    for part in a.years.split(','):
        lo, _, hi = part.partition('-')
        years += list(range(int(lo), int(hi or lo) + 1))
    for y in years:
        run_year(a.run, y, a.out, a.presets.split(','))


if __name__ == '__main__':
    main()
