"""Builds resources/national_income/production_products.csv: the taxes on products and imports (sales taxes, excise
taxes and customs duties) inside each government's taxes on production and imports, in billions of dollars,
2015-2025. It is run by hand. The source is BEA's flat file of annual NIPA series (NipaDataA.txt,
apps.bea.gov/national/Release/TXT/), in thousands of millions with commas.

The items, from NIPA Table 3.5:

1. products_federal: federal taxes on products (line 3: excise taxes and customs duties).
2. products_state: state and local taxes on products (line 19: sales taxes, excise taxes, severance taxes and
   other taxes on products).

The rest of each government's taxes on production and imports (Table 3.2 line 4 and Table 3.3 line 6, the control
rows) is other taxes on production: property taxes, licenses and the like.

    python -I research/rebuild/pipeline/resources_build/build_national_income_products.py <NipaDataA.txt> <out csv>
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
ITEMS = {
    'products_federal': ('LA000236', 'NIPA 3.5 line 3 (LA000236), federal taxes on products'),
    'products_state': ('LA000238', 'NIPA 3.5 line 19 (LA000238), state and local taxes on products'),
}
with open(out, 'w', newline='') as f:
    w = csv.writer(f)
    w.writerow(['year', 'item', 'value_bn', 'source'])
    for y in range(2015, 2026):
        for item, (series, source) in ITEMS.items():
            w.writerow([y, item, round(v[(series, y)], 4), source])
print('written', out)
