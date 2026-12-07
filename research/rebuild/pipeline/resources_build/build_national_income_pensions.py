"""Builds resources/national_income/pensions_nipa.csv: the national totals of the pension and social insurance flows
that pre-tax national income moves between workers and retirees, in billions of dollars, 2015-2025. It is run by
hand. The source is BEA's flat file of annual NIPA series (NipaDataA.txt, apps.bea.gov/national/Release/TXT/), in
thousands of millions with commas.

The items:

1. si_contrib: Social Security and unemployment insurance contributions, employers', employees' and the
   self-employed's (NIPA Table 3.6 lines 5, 7, 24, 28, and line 26 times 12.4 / 15.3, the Social Security part of the
   self-employment tax).
2. si_benefits_ss and si_benefits_ui: Social Security and unemployment insurance benefits (Table 3.12 lines 5
   and 7).
3. pension_contrib_household and pension_benefits: actual household contributions to pension plans and the plans'
   benefit payments and withdrawals (Table 7.20 lines 7 and 21).

    python -I research/rebuild/pipeline/resources_build/build_national_income_pensions.py <NipaDataA.txt> <out csv>
"""
import csv
import sys

src, out = sys.argv[1:3]
v = {}
for r in csv.reader(open(src, encoding='latin-1')):
    if r[0].startswith('%'):
        continue
    if r[2].strip():
        v[(r[0], int(r[1]))] = float(r[2].replace(',', '')) / 1000
# Each item: (series, multiplier) pairs, and the table lines named in the source column.
ITEMS = {
    'si_contrib': ([('L30605', 1), ('A1581C', 1), ('L30622', 1), ('CON544', 1), ('CON520', 12.4 / 15.3)],
                   'NIPA 3.6 lines 5, 7, 24, 28 and 26 x 12.4/15.3 (L30605 + A1581C + L30622 + CON544 + CON520 x 0.8105)'),
    'si_benefits_ss': ([('W823RC', 1)], 'NIPA 3.12 line 5 (W823RC)'),
    'si_benefits_ui': ([('A1589C', 1)], 'NIPA 3.12 line 7 (A1589C)'),
    'pension_contrib_household': ([('Y208RC', 1)], 'NIPA 7.20 line 7 (Y208RC)'),
    'pension_benefits': ([('Y235RC', 1)], 'NIPA 7.20 line 21 (Y235RC)'),
}
with open(out, 'w', newline='') as f:
    w = csv.writer(f)
    w.writerow(['year', 'item', 'value_bn', 'source'])
    for y in range(2015, 2026):
        for item, (series, source) in ITEMS.items():
            w.writerow([y, item, round(sum(m * v[(s, y)] for s, m in series), 4), source])
print('written', out)
