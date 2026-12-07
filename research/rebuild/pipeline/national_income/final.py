"""National income on the year file: the columns of the final configuration (John's decisions of 20 November 2026).

The reweighting step calls this module once per year, after the final weights are known and before the year file is
written: for a past year in the integrated solve (reweight/state_joint.py, write_year_files), for a projection year in
the national solve (reweight/tilt.py, solve_and_write). add_columns returns the columns; the caller appends them to
the records and writes the file once. A projection year starts from an earlier year's file and drops that file's
national income columns on reading (drop_columns, called by scale/start.py).

Each component of national income is a national total for the year (resources/national_income/controls.csv) spread
over the records by one rule. Every column sums, with the final weights, to its total, and the components sum to
pre-tax national income on every record. The rules are those of rules.py, with these choices (the 20 November
memo's configuration, explore/2026-11-20/divs_by_holdings/):

1. Income missing from returns (wages, nonfarm proprietors' income, S corporation profits, rents, farm income): the
   average of PSZ's rule and AS's rule. Half goes by AS's audit stand-in (rules.audit_shares); the other half stays
   where PSZ put it: wages in proportion to wages, business and rental income with the rest of the gap of its
   component. The amounts are AS's reporting gaps, and for nonfarm proprietors BEA's misreporting allowance less the
   Schedule C income that non-filing records already carry.
2. Business income: reported losses are erased first by the gap, then the rest goes in proportion to positive
   reported income (PSZ). Excess depreciation stays with the gap (PSZ).
3. Corporate profits of C corporations (dividends, retained earnings) are split among owners by the Financial
   Accounts' shares: retirement plans (by the retirement shares of rules.retirement_shares), nonprofits and
   government (half per person, half by wages, AS's rule), and households. The households' part of both goes in
   proportion to stock held: stocks and stock funds, 60% of trusts, and the C corporation share of business equity.
4. The corporate tax: a quarter by wages; three quarters over capital with AS's shares for household equity,
   household bonds (by taxable interest), retirement plans and nonprofits (as_ownership.csv); household equity in
   proportion to stock held.
5. The Forbes records follow the same rules as everyone else.
6. Taxes on production less subsidies go in proportion to factor income. Interest, government dividends, business
   transfers and the pension and social insurance flows follow rules.py.
7. The estate tax is borne by heirs (estate_tax.py), in years with inputs in estate_tax.csv.

The same columns come out of the research tool switches.py at its preset "final"; switches.py checks that, record by
record, against this module.
"""
import os

import numpy as np
import pandas as pd

from national_income import estate_tax as ET
from national_income import rules as R

S = R.S
item, share, spread, positive = R.item, R.share, R.spread, R.positive
ESTATE_TABLE = os.path.join(R.RES, 'estate_tax.csv')

# The weight on AS's rule for income missing from returns: the average of PSZ's rule and AS's rule.
AS_WEIGHT = 0.5

# The year file's columns, in order, and what each holds. The first sixteen are components of national income; each
# sums with the weights to its national total. The six flows move pensions and social insurance from workers to
# retirees; each system's three sum to zero. ni_pretax is their sum. The last four are taxes for effective tax rates.
COLUMNS = {
    'ni_wages': 'wages and salaries',
    'ni_employer_health': 'employer contributions for health insurance',
    'ni_employer_pension': 'employer contributions to pension plans',
    'ni_employer_other_insurance': 'employer contributions for life insurance, workers\' compensation and the like',
    'ni_employer_payroll_tax': 'employer contributions for government social insurance',
    'ni_proprietors': 'proprietors\' income (sole proprietors, farms, partnerships)',
    'ni_rent_owner': 'rental income of owner-occupied homes',
    'ni_rent_tenant': 'other rental income of persons',
    'ni_corp_dividends': 'dividends of C corporations',
    'ni_corp_retained': 'undistributed profits of C corporations',
    'ni_corp_tax': 'the corporate tax (federal, state and local, and foreign)',
    'ni_scorp': 'S corporation profits',
    'ni_interest': 'net interest',
    'ni_government_dividends': 'net dividends received by government',
    'ni_other': 'business current transfers and the surplus of government enterprises',
    'ni_production_taxes': 'taxes on production and imports less subsidies (federal, state and local)',
    'ni_pension_contributions': 'private pension contributions taken out (negative)',
    'ni_pension_benefits': 'private pension benefits put in',
    'ni_pension_surplus': 'the private pension systems\' primary surplus',
    'ni_social_insurance_contributions': 'Social Security and unemployment insurance contributions taken out '
                                         '(negative)',
    'ni_social_insurance_benefits': 'Social Security and unemployment benefits put in',
    'ni_social_insurance_surplus': 'the social insurance systems\' primary surplus',
    'ni_pretax': 'pre-tax national income: the sum of the columns above',
    'ni_corp_tax_federal': 'the federal part of ni_corp_tax',
    'ni_production_taxes_federal': 'the federal taxes on production, before subsidies, with the record shares of '
                                   'ni_production_taxes',
    'ni_payroll_addback': 'the Social Security contributions inside ni_social_insurance_contributions, as a positive '
                          'amount (a tax rate that counts payroll tax adds them back to pre-tax income)',
    'ni_estate_tax': 'the federal estate tax borne as an heir (only in years with inputs in estate_tax.csv)',
}
# The internal names of the components and flows (those of rules.py and switches.py), in the order they are summed.
INTERNAL = {'wages': 'ni_wages', 'employer_health': 'ni_employer_health', 'employer_pension': 'ni_employer_pension',
            'employer_other_insurance': 'ni_employer_other_insurance',
            'employer_payroll_tax': 'ni_employer_payroll_tax', 'proprietors': 'ni_proprietors',
            'rent_owner': 'ni_rent_owner', 'rent_tenant': 'ni_rent_tenant', 'dividends_c': 'ni_corp_dividends',
            'retained_c': 'ni_corp_retained', 'corp_tax': 'ni_corp_tax', 'scorp': 'ni_scorp',
            'interest': 'ni_interest', 'dividends_gov': 'ni_government_dividends', 'other': 'ni_other',
            'production_tax_net': 'ni_production_taxes', 'pension_contrib': 'ni_pension_contributions',
            'pension_benefits': 'ni_pension_benefits', 'pension_surplus': 'ni_pension_surplus',
            'si_contrib': 'ni_social_insurance_contributions', 'si_benefits': 'ni_social_insurance_benefits',
            'si_surplus': 'ni_social_insurance_surplus', 'pretax': 'ni_pretax'}
# Each component's control rows in controls.csv.
CONTROLS = {'wages': ['wages'], 'employer_health': ['employer_health'], 'employer_pension': ['employer_pension'],
            'employer_other_insurance': ['employer_other_insurance'],
            'employer_payroll_tax': ['employer_payroll_tax'], 'proprietors': ['proprietors'],
            'rent_owner': ['rent_owner'], 'rent_tenant': ['rent_tenant'], 'dividends_c': ['dividends_c'],
            'retained_c': ['retained_c'], 'corp_tax': R.CORP_TAX_ROWS, 'scorp': ['scorp'], 'interest': ['interest'],
            'dividends_gov': ['dividends_gov'], 'other': ['other'], 'production_tax_net': R.PRODUCTION_ROWS}
FLOWS = {'pension': ['pension_contrib', 'pension_benefits', 'pension_surplus'],
         'social insurance': ['si_contrib', 'si_benefits', 'si_surplus']}

# The items of the year file the rules read. None of them is a capital gain: realized gains are not part of national
# income and no rule here spreads anything by them.
READ = ['weight', 'wages', 'wages1', 'wages2', 'trad_contr_er1', 'trad_contr_er2', 'elective1', 'elective2', 'se1',
        'se2', 'part_se', 'spouse_se_share', 'txbl_pens_dist', 'txbl_ira_dist', 'nontxbl_pens_dist', 'gross_pens_dist',
        'gross_ss', 'ui', 'age_range', 'age1', 'married', 'n_dep', 'filer', 'calc_agi', 'calc_liab_iit_net',
        'calc_liab_pr', 'net_worth', 'sole_prop', 'farm', 'part_active', 'part_passive', 'part_active_loss',
        'part_passive_loss', 'part_179', 'scorp_active', 'scorp_passive', 'scorp_active_loss', 'scorp_passive_loss',
        'scorp_179', 'rent', 'rent_loss', 'farm_rent', 'txbl_int', 'exempt_int', 'inheritance', 'value.dc',
        'value.db', 'w_dc_stock_share', 'value.equities', 'value.trusts', 'value.pass_throughs', 'value.re_fund',
        'value.other_home', 'value.primary_home', 'value.primary_mortgage', 'value.cash', 'value.bonds',
        'value.life_ins', 'value.annuities', 'value.credit_cards', 'value.installment_debt', 'value.other_debt',
        'value.credit_lines']


def drop_columns(df):
    """The records without their national income columns: a projection year computes its own."""
    return df.drop(columns=[c for c in df.columns if c.startswith('ni_')])


def stock_held_shares(df, w, cc):
    """Each record's share of the corporate equity that households hold outside retirement accounts: stocks and stock
    funds, a fixed share of trusts (settings ownership trust_stock_share), and the C corporation share cc of business
    equity."""
    public, private_c = R.household_equity(df, cc, np.zeros(len(w), bool))
    return share(public + private_c, w, 'household equity')


def allocate(df, year, run):
    """Every column for one year's records (internal names), the taxes for effective tax rates, and the year's
    control totals. df holds the items of READ and the final weights; run is the folder of the run's final files,
    which a projection year reads for two other years (rules.read_year)."""
    # 1. The year's tables and the record shares several components use.
    C, published, memo, kind = R.control_totals(year)
    w = item(df, 'weight')
    n = len(w)
    ctx = {'notes': [], 'earners': R.earners(df), 'wage_base': R.wage_base(year, run, df), 'memo': memo,
           'year': year, 'run': run, 'forbes': {'forbes': np.zeros(n, bool)}}
    ctx['retirement'] = Rs = R.retirement_shares(df, w, ctx)
    cc = R.ccorp_share(df, w, 'by_wealth')
    O = R.ownership_shares(year)
    A = R.yearly_amounts(year, C)
    owners_as = R.as_ownership(year)
    audit = R.audit_shares(df, w)
    a = AS_WEIGHT
    cols = {}

    # 2. Compensation of employees. The wage column sets the pay per person that later rules read. Half of AS's
    #    reporting gap in wages goes by the audit stand-in; the rest of the column stays in proportion to wages.
    comp = {}
    for f in [R.wages_component, R.employer_pension, R.employer_other_insurance, R.employer_payroll_tax]:
        comp.update(f(df, w, C, ctx))
    nonprofit = R.nonprofit_share(df, w, ctx['pay'].sum(1))
    moved = a * A['as_gap_wages']
    assert moved < C['wages']
    cols['wages'] = comp['ni_wages'] * (1 - moved / C['wages']) + moved * audit
    cols['employer_health'] = R.employer_health(df, w, C, dict(ctx, notes=[]))['ni_employer_health']
    for k in ['employer_pension', 'employer_other_insurance', 'employer_payroll_tax']:
        cols[k] = comp['ni_' + k]

    # 3. C corporation income without the nonprofits' part. Retained earnings and dividends: retirement plans by the
    #    retirement shares, households in proportion to stock held. The corporate tax: a quarter by wages, three
    #    quarters over capital with AS's shares.
    held = stock_held_shares(df, w, cc)
    total = C['retained_c']
    retained = O['retirement'] * total * Rs['equity'] + O['household'] * total * held
    total = C['dividends_c']
    dividends = O['retirement'] * total * Rs['equity'] + O['household'] * total * held
    total = sum(C[r] for r in R.CORP_TAX_ROWS)
    T = S['ownership']['corp_tax']
    capital = (1 - float(T['wage_share'])) * total
    parts = {'equity': float(owners_as['corp_tax_household_equity']),
             'bonds': float(owners_as['corp_tax_household_bonds']),
             'retirement': float(owners_as['corp_tax_retirement']),
             'nonprofit': float(owners_as['equity_nonprofit'])}
    scale = sum(parts.values())
    assert abs(scale - 1) < 2e-3, scale
    parts = {k: v / scale for k, v in parts.items()}
    tax = spread(float(T['wage_share']) * total, ctx['pay'].sum(1), w, 'corporate tax: wages')
    tax = tax + parts['retirement'] * capital * Rs['equity_as']
    tax = tax + spread(parts['bonds'] * capital, item(df, 'txbl_int'), w, 'corporate tax: bonds')
    tax = tax + parts['equity'] * capital * held
    corporate = {'dividends_c': dividends, 'retained_c': retained, 'corp_tax': tax}
    to_nonprofits = {'dividends_c': O['nonprofit'] * C['dividends_c'], 'retained_c': O['nonprofit'] * C['retained_c'],
                     'corp_tax': parts['nonprofit'] * capital}

    # 4. Proprietors' income. Half of the misreported amount (BEA's allowance less non-filers' own Schedule C income,
    #    and AS's farm gap) goes by the audit stand-in. The rest of the control erases reported losses and then goes
    #    in proportion to positive reported income.
    business = R.business_parts(df)
    nonfilers_own = float((w * item(df, 'sole_prop') * (item(df, 'filer') != 1)).sum())
    m = A['misreporting_proprietors'] - nonfilers_own
    assert m > 0, 'non-filers report more Schedule C income than the misreporting allowance'
    misreported = m + A['as_gap_farm']
    nobody = np.zeros(n, bool)
    erased, _ = R.losses_two_ways({k: business[k] for k in ['sole_prop', 'farm', 'partnership']},
                                  C['proprietors'] - a * misreported, w, nobody, 'proprietors')
    cols['proprietors'] = erased + a * misreported * audit

    # 5. Rental income. Owner-occupied homes by home equity. Tenant rents: half of AS's gap in rents by the audit
    #    stand-in; the rest of the control by reported rents with losses erased, the gap by the value of rental
    #    property.
    cols['rent_owner'] = R.rent_owner(df, w, C, ctx)['ni_rent_owner']
    gap = A['as_gap_rents']
    tenant = R.rent_tenant(df, w, dict(C, rent_tenant=C['rent_tenant'] - a * gap), ctx)['ni_rent_tenant_erase']
    cols['rent_tenant'] = tenant + a * gap * audit

    # 6. The nonprofits' part of C corporation income: half per person, half by wages (AS's rule).
    for k in corporate:
        cols[k] = corporate[k] + to_nonprofits[k] * nonprofit

    # 7. S corporation profits: half of AS's reporting gap by the audit stand-in, the rest with losses erased.
    m = A['as_gap_scorp']
    erased, _ = R.losses_two_ways({'scorp': R.scorp_net(df)}, C['scorp'] - a * m, w, nobody, 'S corporations')
    cols['scorp'] = erased + a * m * audit

    # 8. Interest, government dividends and other income, and production taxes, spread over the income built so far.
    #    rules.py reads the columns under its own names; view gives them those names.
    view = {'ni_' + k: v for k, v in cols.items()}
    view['ni_proprietors_erase'], view['ni_scorp_erase'] = cols['proprietors'], cols['scorp']
    view['ni_rent_tenant_erase'] = cols['rent_tenant']
    cols['interest'] = view['ni_interest'] = R.interest(df, w, C, ctx, view)['ni_interest']
    small = R.other_items(df, w, C, ctx, view)
    cols['dividends_gov'] = view['ni_dividends_gov'] = small['ni_dividends_gov']
    cols['other'] = view['ni_other'] = small['ni_other']
    factor = share(positive(R.market_income(view) + cols['dividends_gov'] + cols['other']), w,
                   'production taxes by factor income')
    cols['production_tax_net'] = sum(C[r] for r in R.PRODUCTION_ROWS) * factor

    # 9. Pensions and social insurance: contributions out, benefits in, each system's primary surplus spread so that
    #    its three columns sum to zero.
    flows = R.pension_identity(df, w, C, ctx, view)
    for k in FLOWS['pension'] + FLOWS['social insurance']:
        cols[k] = flows['ni_' + k]
    cols['pretax'] = sum(cols.values())

    # 10. The taxes an effective tax rate needs: the federal part of the corporate tax and the federal taxes on
    #     production (each with the record shares of its income column), the Social Security contributions taken out
    #     of pre-tax income, and the estate tax.
    taxes = {'ni_corp_tax_federal': R.corp_tax_by_government(cols['corp_tax'], w, C, None)['federal'],
             'ni_production_taxes_federal': C['production_tax_federal'] * factor,
             'ni_payroll_addback': flows['ni_payroll_addback']}
    estate = ET.year_inputs(ESTATE_TABLE, year)
    if estate is not None:
        taxes['ni_estate_tax'] = ET.heirs_estate_tax(df, *estate)
    return cols, taxes, C, published, estate


def checks(cols, taxes, w, C, published, estate, year):
    """The stops. Each component column equals its control to the dollar (settings checks dollars); each system's
    pension or social insurance columns sum to zero; pre-tax national income sums to national income; the federal
    taxes sum to their control rows and the estate tax to the year's actual tax; pre-tax national income equals the
    sum of its parts on every record; no value is missing. Returns the table of comparisons; a miss stops the run."""
    tol = float(S['checks']['dollars'])
    rows = []
    for name, controls in CONTROLS.items():
        rows.append((INTERNAL[name], 'control ' + ' + '.join(controls), sum(C[c] for c in controls),
                     float((w * cols[name]).sum())))
    for system, names in FLOWS.items():
        rows.append((', '.join(INTERNAL[k] for k in names), f'{system} flows sum to zero', 0.0,
                     float(sum((w * cols[k]).sum() for k in names))))
    national = sum(C.values())
    rows.append(('ni_pretax', 'national income (sum of the control components)', national,
                 float((w * cols['pretax']).sum())))
    rows.append(('ni_corp_tax_federal', 'control corp_tax_federal', C['corp_tax_federal'],
                 float((w * taxes['ni_corp_tax_federal']).sum())))
    rows.append(('ni_production_taxes_federal', 'control production_tax_federal', C['production_tax_federal'],
                 float((w * taxes['ni_production_taxes_federal']).sum())))
    if estate is not None:
        rows.append(('ni_estate_tax', 'net estate tax (estate_tax.csv)', estate[0],
                     float((w * taxes['ni_estate_tax']).sum())))
    table = pd.DataFrame(rows, columns=['column', 'control', 'control_dollars', 'file_dollars'])
    table.insert(0, 'year', year)
    table['difference_dollars'] = table['file_dollars'] - table['control_dollars']
    table['ok'] = table['difference_dollars'].abs() <= tol
    info = pd.DataFrame([{'year': year, 'column': 'control components', 'control': 'published national income',
                          'control_dollars': published, 'file_dollars': national,
                          'difference_dollars': national - published, 'ok': True}])
    table = pd.concat([table, info], ignore_index=True)
    # Pre-tax national income equals the sum of its parts on every record. The parts are added again here in another
    # order, so the two sums may differ by rounding: by at most a billionth of the sum of the parts' sizes.
    parts = np.stack([v for k, v in cols.items() if k != 'pretax'], 1)
    gap = np.abs(cols['pretax'] - parts.sum(1))
    assert (gap <= 1e-9 * np.abs(parts).sum(1) + 1e-6).all(), \
        f'national income {year}: ni_pretax differs from the sum of its parts by up to {gap.max()}'
    for k, v in list(cols.items()) + list(taxes.items()):
        assert np.isfinite(v).all(), \
            f'national income {year}: {INTERNAL.get(k, k)} has {int((~np.isfinite(v)).sum())} missing values'
    bad = table[~table['ok']]
    assert bad.empty, f'national income {year}: controls missed:\n' + bad.to_string()
    return table


def add_columns(df, year, run):
    """The national income columns of one year's records, under the year file's names (COLUMNS), and the table of
    checks. df holds the items of READ with the final weights. Every check runs; a failure stops the run."""
    cols, taxes, C, published, estate = allocate(df, year, run)
    table = checks(cols, taxes, item(df, 'weight'), C, published, estate, year)
    out = {INTERNAL[k]: v for k, v in cols.items()}
    out.update(taxes)
    assert list(out) == [c for c in COLUMNS if c in out], 'the columns are not in the order of COLUMNS'
    R.say(f'national income {year}: {len(out)} columns, every check passed; pre-tax national income '
          f'{float((item(df, "weight") * cols["pretax"]).sum()) / R.BN:,.1f} bn')
    return out, table
