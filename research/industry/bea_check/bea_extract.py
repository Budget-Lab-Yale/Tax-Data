import sys, openpyxl, pandas as pd
d = sys.argv[1]
mk = openpyxl.load_workbook(f'{d}/IOMake_Before_Redefinitions_PRO_1997-2023_Summary.xlsx', read_only=True)
us = openpyxl.load_workbook(f'{d}/IOUse_Before_Redefinitions_PRO_1997-2023_Summary.xlsx', read_only=True)
num = lambda v: float(v) if isinstance(v, (int, float)) else 0.0
out = []
for y in range(2014, 2024):
    rows = list(mk[str(y)].iter_rows(values_only=True))
    hdr = rows[6]; ti = hdr.index('Total Industry Output')
    make = {r[0]: (r[1], num(r[ti])) for r in rows[7:] if r[0] and r[1] and isinstance(r[ti], (int, float))}
    urows = list(us[str(y)].iter_rows(values_only=True))
    codes = urows[5]
    V = {k: next(r for r in urows if r[0] == k) for k in ('V001', 'V002', 'V003')}
    comp = V['V001']
    for j, c in enumerate(codes):
        if c in make:
            out.append({'year': y, 'bea_code': c, 'bea_name': make[c][0], 'output_musd': make[c][1],
                        'comp_employees_musd': num(comp[j]), 'value_added_musd': sum(num(V[k][j]) for k in V)})
df = pd.DataFrame(out)
df.to_csv(sys.argv[2], index=False)
print(df[df.year == 2023].to_string(index=False))
