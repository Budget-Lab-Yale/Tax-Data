"""
Writes the calibration targets the industry imputation reads, as plain CSVs in targets/:

  bea_employees.csv   year, nipa_series, nipa_name, codes (BEA summary codes, '|'-joined), employees
                      BEA NIPA Table 6.4D full-time and part-time employees (annual average jobs),
                      from output/employment_check/source_data/NipaDataA.txt. One row per 6.4D line
                      used; a line can hold several BEA codes (real estate = HS + ORE, federal
                      general government = GFGD + GFGN).
  soi_schedule_c.csv  year, soi_sector, codes, returns, net_income
                      IRS SOI nonfarm sole proprietorships, Table 1, number of returns and net income
                      less deficit (dollars) by industrial sector, from the shared IRS-Ind store.

Run once (needs xlrd for the SOI .xls files):
  module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
  PYTHONPATH=<dir with xlrd>:$PYTHONPATH python3 -P -s build_targets.py
"""
import os
import sys

import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, '..', 'employment_check'))
sys.path.insert(0, os.path.join(HERE, '..', 'verification2'))
from employment_check import NIPA, NIPA_LABEL, load_nipa  # noqa: E402
import employment_check  # noqa: E402
from check_soi_qcew import SOI_SECTORS, read_soi  # noqa: E402

OUT = os.path.join(HERE, 'targets')


def main():
    os.makedirs(OUT, exist_ok=True)
    employment_check.YEARS = range(2014, 2024)
    nipa = load_nipa(os.path.join(HERE, '..', 'employment_check', 'source_data', 'NipaDataA.txt'))
    groups = {}
    for code, ser in NIPA.items():
        groups.setdefault(ser, []).append(code)
    rows = []
    for ser, codes in groups.items():
        for y in nipa.columns:
            rows.append({'year': y, 'nipa_series': ser, 'nipa_name': NIPA_LABEL.get(ser, codes[0]),
                         'codes': '|'.join(codes), 'employees': nipa.loc[ser, y]})
    e = pd.DataFrame(rows)
    assert e.employees.notna().all()
    e.to_csv(os.path.join(OUT, 'bea_employees.csv'), index=False)

    rows = []
    for y in range(2015, 2024):
        s, tot = read_soi(y)
        for sec, r in s.iterrows():
            rows.append({'year': y, 'soi_sector': sec, 'codes': '|'.join(SOI_SECTORS[sec]),
                         'returns': r.soi_returns, 'net_income': r.soi_net_income})
    pd.DataFrame(rows).to_csv(os.path.join(OUT, 'soi_schedule_c.csv'), index=False)
    print(e.groupby('year').employees.sum().div(1e6).round(2).to_dict())
    print(pd.DataFrame(rows).groupby('year')[['returns', 'net_income']].sum().div(1e6).round(1))


if __name__ == '__main__':
    main()
