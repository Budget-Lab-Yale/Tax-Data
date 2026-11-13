"""Builds the two tables that the national income switches read (resources/national_income/).

switch_amounts.csv: the yearly national amounts that a switch moves from one rule to another.
  - misreporting_wages, misreporting_proprietors: BEA's allowances for income missing from tax returns, in wages (NIPA
    Table 7.18 line 2) and in nonfarm proprietors' income (NIPA Table 7.14 line 2).
  - misreporting_scorp: the same allowance inside S corporation profits (BEA's prototype S corporation accounts as
    revised in 2024, read from the sheet "business" of Piketty, Saez and Zucman's 2026 workbook).
  - property_tax_total: state and local property taxes (NIPA Tables 3.20 and 3.21, line 9).
  - property_tax_owner_occupied: the housing sector's taxes on production (NIPA Table 7.4.5 line 15) times
    owner-occupied housing's share of nonfarm housing gross value added (lines 9 and 8). BEA does not publish the
    owner-occupied part of line 15 in that table, so the share of value added stands in for it.

as_ownership.csv: Auten and Splinter's (AS) ownership shares by year, from their 2024 workbook.
  - equity_*: the shares of C corporation equity held by households, by pension plans and life insurers, and by
    nonprofits and government (sheet C12, block 4).
  - db_share: defined benefit plans' share of the corporate equity that pension plans hold (sheet C12, block 5).
  - corp_tax_*: the shares of corporate capital that AS use for the capital part of the corporate tax (sheet C13,
    block 3): household equity, household bonds, pension plans and life insurers, nonprofits.
  - property_tax_*: the shares of business capital that AS use for business property taxes (sheet C13, block 4):
    the same four holders and household pass-through assets.

Usage: python3 build_national_income_switches.py <folder of extracts> <resources/national_income folder>
The folder of extracts holds nipa_series_for_switches.csv (lines of BEA's annual flat file NipaDataA.txt, release of
30 September 2026) and the workbook sheets written as CSV by extract_sheets.py.
"""
import csv
import os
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
    if ('W737RC', y) in nipa:
        add(y, 'property_tax_total', nipa[('W737RC', y)] + nipa[('W837RC', y)],
            'NIPA 3.20 line 9 plus 3.21 line 9 (W737RC + W837RC)')
        owner = nipa[('B1300C', y)] / nipa[('B499RC', y)]
        add(y, 'property_tax_owner_occupied', nipa[('B1031C', y)] * owner,
            'NIPA 7.4.5 line 15 times line 9 over line 8 (B1031C x B1300C / B499RC)')

# 2. S corporation misreporting from PSZ's 2026 workbook, sheet "business" (column 31 of the sheet, "S-corps" under
#    "Of which: unreported income"; its note: prototype BEA S corporation accounts, revised 2024).
with open(os.path.join(src, 'PSZ2026__business.csv')) as f:
    sheet = list(csv.reader(f))
assert sheet[2][30] == 'S-corps' and sheet[2][26].startswith('Of which: unreported income'), sheet[2][26:31]
for r in sheet[4:]:
    if r and r[0].isdigit() and int(r[0]) in years and r[30] != '':
        add(int(r[0]), 'misreporting_scorp', float(r[30]), 'PSZ 2026 workbook, sheet business, S corporation '
            'unreported income (BEA prototype S corporation accounts, revised 2024)')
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
    row = {'year': y, 'equity_household': float(a[17]), 'equity_retirement': float(a[18]),
           'equity_nonprofit': float(a[19]), 'db_share': db / (db + dc),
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
