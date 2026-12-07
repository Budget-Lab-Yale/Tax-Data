"""Builds the five tables that the national income switches read (resources/national_income/).

switch_amounts.csv: the yearly national amounts that a switch moves from one rule to another.
  - misreporting_wages, misreporting_proprietors: BEA's allowances for income missing from tax returns, in wages (NIPA
    Table 7.18 line 2) and in nonfarm proprietors' income (NIPA Table 7.14 line 2).
  - business_transfers: business current transfer payments, net (NIPA Table 1.12 line 21), the part of the control
    component "other" that AS's program spreads with sales taxes (their input subtr is these transfers less
    subsidies).
  - misreporting_scorp: the same allowance inside S corporation profits (BEA's prototype S corporation accounts as
    revised in 2024, read from the sheet "business" of Piketty, Saez and Zucman's 2026 workbook).
  - property_tax_total: state and local property taxes (NIPA Tables 3.20 and 3.21, line 9).
  - property_tax_owner_occupied: the housing sector's taxes on production (NIPA Table 7.4.5 line 15) times
    owner-occupied housing's share of nonfarm housing gross value added (lines 9 and 8). BEA does not publish the
    owner-occupied part of line 15 in that table, so the share of value added stands in for it.
  - fiduciary_undistributed_dividends: the dividends that trusts and estates receive and keep (AS's 2024 workbook,
    sheet C22).
  - property_tax_housing_sector: the housing sector's taxes on production, owner- and tenant-occupied together (NIPA
    Table 7.4.5 line 15). AS treat all of it as real estate taxes on owner-occupied homes (their workbook, sheet
    C10, column "Pers. real estate taxes", source "NIPA 7.4.5 line 15"; their program input rtx).
  - as_gap_wages, as_gap_scorp, as_gap_rents, as_gap_farm: AS's reporting gaps, the difference between the national
    accounts and AS's tax data for wages, S corporation income, rents and farm income (the yearly inputs wgu, scpu,
    rentu and farmu that their workbook's sheet "PROGRAM INPUTS" passes to their program; millions of dollars there).
  - fsa_contributions: AS's estimate of contributions to flexible spending accounts (their program input fsa).

as_ownership.csv: Auten and Splinter's (AS) ownership shares by year, from their 2024 workbook.
  - equity_*: the shares of C corporation equity held by households, by pension plans and life insurers, and by
    nonprofits and government (sheet C12, block 4).
  - db_share: the weight on AS's stand-in for defined benefit claims in every retirement allocation: the yearly
    input frdb of AS's program (sheet "PROGRAM INPUTS"; the same statements are lines 855-861 of AS's SAS program).
    It is sheet C12's block 5 rounded to three decimals.
  - imputed_rent_share_by_deducted_taxes: the part of real estate taxes that itemizers deduct, (rtx - xiptx) / rtx
    from the program inputs. AS's program gives that part of imputed rent to itemizers through 2017 (SAS lines
    5122-5126); from 2018 it uses fixed group shares instead (lines 5305-5307), so the 2018 and 2019 values are
    not used.
  - corp_tax_*: the shares of corporate capital that AS use for the capital part of the corporate tax (sheet C13,
    block 3): household equity, household bonds, pension plans and life insurers, nonprofits.
  - property_tax_*: the shares of business capital that AS use for business property taxes (sheet C13, block 4):
    the same four holders and household pass-through assets.

psz_business_split.csv: sole proprietors' share of proprietors' income in PSZ's series, by year (farms counted with
  sole proprietors; the rest is partnerships), from two vintages.
  - sole_share: PSZ's 2022-vintage appendix II, sheet compopeincdet (the output behind their Tables B2b and B2f):
    capital and labor income of sole proprietors (mixk_s, mixl_s) over all proprietors' income (mixk, mixl), all
    adults. The same source and method as explore/2026-11-13/national_income/gap_psz/GAP.md, whose extract of the
    sheet (tables/psz_components.csv) is read here.
  - sole_share_psz2026: PSZ's 2026 workbook, sheet "business", block "Aggregates": sole proprietors' income less the
    business property taxes the sheet adds to it, over that plus partnerships' income less its property taxes and
    less royalties (the sheet counts royalties with partnerships; NIPA and controls.csv count them with rents). In
    2019 it is 50.5%; the same workbook's sheet DataFig3 gives 50.2% for nonfarm businesses alone.

psz_owner_and_partnership_shares.csv: two yearly shares from the national totals that PSZ's 2022 programs read
  (appendix workbook I, sheet ParametersStata, written as text by the replication agent's xlsx_dump.py).
  - c_equity_household_share: households' part of C corporation equity income, ttfkequ_c / (ttfkequ_c +
    ttfkpen_eq). PSZ give household-held and pension-held C corporation equity the same yield, and nonprofits no
    part of it.
  - partnership_capital_share: the capital component of partnership income over the capital and labor components,
    ttfkbus_p / (ttfkbus_p + ttfllbu_p).
  - fixed_income_yield and scorp_yield: the income per dollar of wealth that PSZ use to turn interest and S
    corporation income into wealth, ttfkfix / (ttinttaxw + ttmmbondfund + ttmiscw) and ttfkequ_s / ttscorw. The
    switch top_tail_forbes uses them to size the wealth of the 400 richest that is not C corporation equity.
  - top400_wealth_bn and household_c_equity_bn: the Forbes 400's wealth (top400) and households' C corporation
    equity (ttdivw) in PSZ's totals, for the value of the switch that takes the 400's share from PSZ's own totals.

retirement_db_shares.csv: defined benefit plans' share of what retirement plans hold, by year, measured two ways.
  - db_share_equity: corporate equity of private, state and local, and federal railroad defined benefit plans over
    all retirement-held corporate equity (Financial Accounts; the retirement total is equity_ownership.csv's).
  - db_share_interest: interest received by defined benefit plans (NIPA Table 7.21 line 11) over interest received
    by all pension plans (NIPA Table 7.20 line 12).
  Both were computed on 13 November 2026 in explore/2026-11-13/national_income/loose_ends/ (scripts q1_shares.py and
  q1_nipa_interest.py, which name the series); their two output tables are read here.

Usage: python3 build_national_income_switches.py <folder of extracts> <resources/national_income folder>
The folder of extracts holds nipa_series_for_switches.csv (lines of BEA's annual flat file NipaDataA.txt, release of
30 September 2026) and the workbook sheets written as CSV by extract_sheets.py. The royalties are read from
controls.csv in the resources folder.
"""
import csv
import os
import re
import sys

src, out = sys.argv[1], sys.argv[2]

# 1. The NIPA series, in billions of dollars (the flat file is in millions).
nipa = {}
with open(os.path.join(src, 'nipa_series_for_switches.csv')) as f:
    for code, year, value in csv.reader(f):
        nipa[(code, int(year))] = float(value.replace(',', '')) / 1000.0
years = range(2015, 2026)
rows = []


def add(year, item, value, source):
    rows.append({'year': year, 'item': item, 'value_bn': round(value, 4), 'source': source})


for y in years:
    if ('BA07RC', y) in nipa:
        add(y, 'misreporting_wages', nipa[('BA07RC', y)], 'NIPA 7.18 line 2 (BA07RC)')
    if ('B2636C', y) in nipa:
        add(y, 'misreporting_proprietors', nipa[('B2636C', y)], 'NIPA 7.14 line 2 (B2636C)')
    if ('B029RC', y) in nipa:
        add(y, 'business_transfers', nipa[('B029RC', y)], 'NIPA 1.12 line 21 (B029RC)')
    if ('W737RC', y) in nipa:
        add(y, 'property_tax_total', nipa[('W737RC', y)] + nipa[('W837RC', y)],
            'NIPA 3.20 line 9 plus 3.21 line 9 (W737RC + W837RC)')
        owner = nipa[('B1300C', y)] / nipa[('B499RC', y)]
        add(y, 'property_tax_owner_occupied', nipa[('B1031C', y)] * owner,
            'NIPA 7.4.5 line 15 times line 9 over line 8 (B1031C x B1300C / B499RC)')
        add(y, 'property_tax_housing_sector', nipa[('B1031C', y)], 'NIPA 7.4.5 line 15 (B1031C)')

# 2. S corporation misreporting from PSZ's 2026 workbook, sheet "business" (column 31 of the sheet, "S-corps" under
#    "Of which: unreported income"; its note: prototype BEA S corporation accounts, revised 2024).
with open(os.path.join(src, 'PSZ2026__business.csv')) as f:
    sheet = list(csv.reader(f))
assert sheet[2][30] == 'S-corps' and sheet[2][26].startswith('Of which: unreported income'), sheet[2][26:31]
for r in sheet[4:]:
    if r and r[0].isdigit() and int(r[0]) in years and r[30] != '':
        add(int(r[0]), 'misreporting_scorp', float(r[30]), 'PSZ 2026 workbook, sheet business, S corporation '
            'unreported income (BEA prototype S corporation accounts, revised 2024)')
# 2b. Dividends that trusts and estates receive and do not distribute, from AS's 2024 workbook, sheet C22 (block
#     "Undistributed fiduciary income", column Dividends; millions of dollars).
with open(os.path.join(src, 'AutenSplinter-IncomeIneq-2024__C22-Fiduciary.csv')) as f:
    c22 = list(csv.reader(f))
assert c22[2][13].startswith('Undistributed fiduciary') and c22[3][14] == 'Dividends', (c22[2][13], c22[3][14])
for r in c22[4:]:
    if r and r[0].isdigit() and int(r[0]) in years and len(r) > 14 and r[14] != '':
        add(int(r[0]), 'fiduciary_undistributed_dividends', float(r[14]) / 1000.0,
            'AS 2024 workbook, sheet C22, undistributed fiduciary income, dividends')
# 2c. AS's yearly program inputs (2024 workbook, sheet "PROGRAM INPUTS"): statements of the form
#     "%let wgu2019=159267.751;", in millions of dollars.
with open(os.path.join(src, 'AutenSplinter-IncomeIneq-2024__INPUTS.csv')) as f:
    inputs = {(m.group(1), int(m.group(2))): m.group(3)
              for m in re.finditer(r'%let ([A-Za-z_]+?)(\d{4}) *= *([-0-9.eE]+)', f.read())}
for name, item, what in [('wgu', 'as_gap_wages', 'reporting gap in wages'),
                         ('scpu', 'as_gap_scorp', 'reporting gap in S corporation income'),
                         ('rentu', 'as_gap_rents', 'reporting gap in rents'),
                         ('farmu', 'as_gap_farm', 'reporting gap in farm income'),
                         ('fsa', 'fsa_contributions', 'contributions to flexible spending accounts')]:
    for y in range(2015, 2020):
        add(y, item, float(inputs[(name, y)]) / 1000.0, f'AS 2024 workbook, sheet PROGRAM INPUTS, {name}: {what}')
rows.sort(key=lambda r: (r['item'], r['year']))
with open(os.path.join(out, 'switch_amounts.csv'), 'w', newline='') as f:
    wr = csv.DictWriter(f, fieldnames=['year', 'item', 'value_bn', 'source'])
    wr.writeheader()
    wr.writerows(rows)
print('switch_amounts.csv', len(rows), 'rows')

# 3. AS's ownership shares (2024 workbook). Columns are counted from zero in the sheet as written to CSV.
with open(os.path.join(src, 'AutenSplinter-IncomeIneq-2024__C12-CorpOwn.csv')) as f:
    c12 = list(csv.reader(f))
with open(os.path.join(src, 'AutenSplinter-IncomeIneq-2024__C13-CapOwn.csv')) as f:
    c13 = list(csv.reader(f))
assert c12[2][17] == '4. Shares' and c12[2][21].startswith('5. Pension C corp'), c12[2][17:22]
assert c13[2][11].startswith('3. Asset Shares (without') and c13[2][16].startswith('4. Asset Shares (with'), c13[2]
own = []
by_year = {int(r[0]): r for r in c12[4:70] if r and r[0].isdigit()}       # the first block of the sheet, by year
cap = {int(r[0]): r for r in c13[4:70] if r and r[0].isdigit()}
for y in range(2015, 2020):
    a, b = by_year[y], cap[y]
    db, dc = float(a[21]), float(a[22])
    assert abs(db / (db + dc) - float(inputs[('frdb', y)])) < 6e-4, (y, db / (db + dc), inputs[('frdb', y)])
    rtx, not_deducted = float(inputs[('rtx', y)]), float(inputs[('xiptx', y)])
    row = {'year': y, 'equity_household': float(a[17]), 'equity_retirement': float(a[18]),
           'equity_nonprofit': float(a[19]), 'db_share': float(inputs[('frdb', y)]),
           'imputed_rent_share_by_deducted_taxes': (rtx - not_deducted) / rtx,
           'corp_tax_household_equity': float(b[11]), 'corp_tax_household_bonds': float(b[12]),
           'corp_tax_retirement': float(b[13]), 'corp_tax_nonprofit': float(b[14]),
           'property_tax_household_equity': float(b[16]), 'property_tax_household_bonds': float(b[17]),
           'property_tax_retirement': float(b[18]), 'property_tax_passthrough': float(b[19]),
           'property_tax_nonprofit': float(b[20])}
    own.append({k: (v if k == 'year' else round(v, 6)) for k, v in row.items()})
with open(os.path.join(out, 'as_ownership.csv'), 'w', newline='') as f:
    wr = csv.DictWriter(f, fieldnames=list(own[0]))
    wr.writeheader()
    wr.writerows(own)
print('as_ownership.csv', len(own), 'rows')

# 4. PSZ's split of proprietors' income between sole proprietors and partnerships, by year.
with open(os.path.join(src, 'PSZ2022AppendixII__compopeincdet_components.csv')) as f:
    v = {(int(r['year']), r['item']): float(r['share_of_ni']) for r in csv.DictReader(f) if r['group'] == 'all'}
# 4b. The same share in PSZ's 2026 workbook, sheet "business" (columns counted from zero: 6 partnerships, 7 sole
#     proprietors, 36 and 37 the business property taxes inside each). Royalties (controls.csv, NIPA 7.9 line 7)
#     are taken out of partnerships.
assert sheet[2][6] == 'Of which: partnerships' and sheet[2][7] == 'Of which: sole prop', sheet[2][6:8]
assert sheet[2][36].startswith('Partner') and sheet[2][37] == 'Sole props', sheet[2][36:38]
with open(os.path.join(out, 'controls.csv')) as f:
    royalties = {int(r['year']): float(r['value_bn']) for r in csv.DictReader(f) if r['component'] == 'rent_royalties'}
business = {int(r[0]): r for r in sheet[4:] if r and r[0].isdigit()}
split = []
for y in sorted({k[0] for k in v}):
    sole = (v[(y, 'mixk_s')] + v[(y, 'mixl_s')]) / (v[(y, 'mixk')] + v[(y, 'mixl')])
    b = business[y]
    sole_26 = float(b[7]) - float(b[37])
    part_26 = float(b[6]) - float(b[36]) - royalties[y]
    split.append({'year': y, 'sole_share': round(sole, 5), 'sole_share_psz2026': round(sole_26 / (sole_26 + part_26), 5),
                  'source': 'sole_share: PSZ 2022 vintage appendix II, sheet compopeincdet: (mixk_s + mixl_s) / '
                            '(mixk + mixl), all adults. sole_share_psz2026: PSZ 2026 workbook, sheet business, sole '
                            'proprietors over sole proprietors and partnerships, each less its business property '
                            'taxes, partnerships less royalties'})
with open(os.path.join(out, 'psz_business_split.csv'), 'w', newline='') as f:
    wr = csv.DictWriter(f, fieldnames=['year', 'sole_share', 'sole_share_psz2026', 'source'])
    wr.writeheader()
    wr.writerows(split)
print('psz_business_split.csv', len(split), 'rows')

# 4c. PSZ's owner split of C corporation equity income and their capital share of partnership income, by year.
#     The dump has one line per sheet row; each cell is "column letter:value =formula".
names, by_year_psz = None, {}
with open(os.path.join(src, 'PSZ2022AppendixI__ParametersStata.tsv')) as f:
    for line in f:
        cells = {c.split(':', 1)[0]: c.split(':', 1)[1].split(' =')[0] for c in line.rstrip('\n').split('\t')[1:]}
        if names is None:
            names = {v: k for k, v in cells.items()}
        elif cells.get('A', '').replace('.0', '').isdigit():
            by_year_psz[int(float(cells['A']))] = cells
psz_rows = []
for y in range(2015, 2020):
    v = {k: float(by_year_psz[y][names[k]]) for k in ['ttfkequ_c', 'ttfkpen_eq', 'ttfkbus_p', 'ttfllbu_p', 'ttfkfix',
                                                       'ttinttaxw', 'ttmmbondfund', 'ttmiscw', 'ttfkequ_s', 'ttscorw',
                                                       'top400', 'ttdivw']}
    psz_rows.append({'year': y, 'c_equity_household_share': round(v['ttfkequ_c'] / (v['ttfkequ_c'] + v['ttfkpen_eq']), 5),
                     'partnership_capital_share': round(v['ttfkbus_p'] / (v['ttfkbus_p'] + v['ttfllbu_p']), 5),
                     'fixed_income_yield': round(v['ttfkfix'] / (v['ttinttaxw'] + v['ttmmbondfund'] + v['ttmiscw']), 6),
                     'scorp_yield': round(v['ttfkequ_s'] / v['ttscorw'], 6),
                     'top400_wealth_bn': round(v['top400'] / 1000.0, 3),
                     'household_c_equity_bn': round(v['ttdivw'] / 1000.0, 3),
                     'source': 'PSZ 2022 appendix workbook I, sheet ParametersStata: ttfkequ_c, ttfkpen_eq, ttfkbus_p, '
                               'ttfllbu_p, ttfkfix, ttinttaxw, ttmmbondfund, ttmiscw, ttfkequ_s, ttscorw, top400, ttdivw'})
with open(os.path.join(out, 'psz_owner_and_partnership_shares.csv'), 'w', newline='') as f:
    wr = csv.DictWriter(f, fieldnames=list(psz_rows[0]))
    wr.writeheader()
    wr.writerows(psz_rows)
print('psz_owner_and_partnership_shares.csv', len(psz_rows), 'rows')

# 5. Defined benefit plans' share of retirement-held equity and of pension plans' interest, by year.
with open(os.path.join(src, 'loose_ends__q1_shares_by_year.csv')) as f:
    eq = {int(r['year']): float(r['db_share_of_retirement_equity']) for r in csv.DictReader(f)}
with open(os.path.join(src, 'loose_ends__q1_db_share_of_pension_interest.csv')) as f:
    it = {int(r['year']): float(r['db_share']) for r in csv.DictReader(f)}
assert sorted(eq) == sorted(it)
with open(os.path.join(out, 'retirement_db_shares.csv'), 'w', newline='') as f:
    wr = csv.DictWriter(f, fieldnames=['year', 'db_share_equity', 'db_share_interest'])
    wr.writeheader()
    wr.writerows({'year': y, 'db_share_equity': eq[y], 'db_share_interest': it[y]} for y in sorted(eq))
print('retirement_db_shares.csv', len(eq), 'rows')
