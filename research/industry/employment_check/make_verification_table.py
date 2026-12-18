"""
One verification table: share of wage earners by sector in the tax file (imputed industry),
the raw CPS, BEA employees (NIPA 6.4D) and BLS payroll jobs (CES), for 2023, plus a
summary of every year 2015-2023. Reads the outputs of employment_check.py.

Writes verification_table_2023.csv, verification_summary_by_year.csv and
verification_table.xlsx (both tables as sheets; needs openpyxl on PYTHONPATH).
"""
import os
import sys

import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
YEAR = 2023
sys.path.insert(0, HERE)
from employment_check import CES, NIPA  # noqa: E402

NOTES = {
    'Federal government': 'BLS payroll counts exclude the military; the file (calibrated to BEA pay) and BEA include it.',
    'Retail trade': 'Official counts are jobs: second part-time jobs count again. The file gives each person one industry (longest job).',
    'Accommodation and food services': 'As retail: many second and part-time jobs, counted as jobs in the official data.',
    'Health care and social assistance': 'Partly multiple jobs (e.g. home health aides with two employers).',
    'State and local government': 'Calibrated to BEA compensation, which includes generous government benefits, so slightly more workers.',
    'Educational services (private)': 'The CPS reports more education workers; calibration moved some to other industries.',
}


def rating(gap):
    a = abs(gap)
    return 'Close (within 0.5 pt)' if a <= 0.5 else ('Near (0.5-1 pt)' if a <= 1 else 'Off (more than 1 pt)')


def main():
    det = pd.read_csv(os.path.join(HERE, 'check_vs_bea_employees_by_industry.csv'))
    sec = pd.read_csv(os.path.join(HERE, 'check_vs_bls_ces_by_sector.csv'))
    summ = pd.read_csv(os.path.join(HERE, 'check_summary_by_year.csv'))

    # BEA employees summed to the BLS sectors (BEA's federal line includes the military)
    code_to_ser = NIPA
    d = det[det.year == YEAR].set_index('group').benchmark_jobs
    bea_sector = {}
    for key, (name, codes) in CES.items():
        sers = sorted({code_to_ser[c] for c in codes})
        bea_sector[name] = d.reindex(sers).sum()
    s = sec[sec.year == YEAR].set_index('industry')
    t = pd.DataFrame({
        'Sector': s.index,
        'Tax file workers (millions)': s.file_workers.to_numpy() / 1e6,
        'BLS payroll jobs (millions)': s.benchmark_jobs.to_numpy() / 1e6,
        'Tax file share (%)': s.file_share_pct.to_numpy(),
        'Raw CPS share (%)': s.cps_share_pct.to_numpy(),
        'BEA employees share (%)': [bea_sector[n] for n in s.index],
        'BLS payroll share (%)': s.benchmark_share_pct.to_numpy(),
    })
    t['BEA employees share (%)'] = 100 * t['BEA employees share (%)'] / t['BEA employees share (%)'].sum()
    t['Tax file minus BLS (pts)'] = t['Tax file share (%)'] - t['BLS payroll share (%)']
    t['Raw CPS minus BLS (pts)'] = t['Raw CPS share (%)'] - t['BLS payroll share (%)']
    t['Tax file minus BEA (pts)'] = t['Tax file share (%)'] - t['BEA employees share (%)']
    t['Calibration moved it closer to BLS?'] = (t['Tax file minus BLS (pts)'].abs() < t['Raw CPS minus BLS (pts)'].abs()).map(
        {True: 'Yes', False: 'No'})
    t['Tax file vs BLS'] = t['Tax file minus BLS (pts)'].map(rating)
    t['Why there is a gap'] = t.Sector.map(NOTES).fillna('')
    tot = {'Sector': 'ALL SECTORS (excl. farms, forestry, fishing)',
           'Tax file workers (millions)': t['Tax file workers (millions)'].sum(),
           'BLS payroll jobs (millions)': t['BLS payroll jobs (millions)'].sum(),
           'Tax file share (%)': 100, 'Raw CPS share (%)': 100, 'BEA employees share (%)': 100,
           'BLS payroll share (%)': 100,
           'Tax file minus BLS (pts)': 0.5 * t['Tax file minus BLS (pts)'].abs().sum(),
           'Raw CPS minus BLS (pts)': 0.5 * t['Raw CPS minus BLS (pts)'].abs().sum(),
           'Tax file minus BEA (pts)': 0.5 * t['Tax file minus BEA (pts)'].abs().sum(),
           'Calibration moved it closer to BLS?': f"{(t['Calibration moved it closer to BLS?'] == 'Yes').sum()} of {len(t)} sectors",
           'Tax file vs BLS': f"{(t['Tax file vs BLS'].str.startswith('Close')).sum()} close, "
                              f"{(t['Tax file vs BLS'].str.startswith('Near')).sum()} near, "
                              f"{(t['Tax file vs BLS'].str.startswith('Off')).sum()} off",
           'Why there is a gap': 'Gap columns in this row: share of workers that would have to change sector to match (dissimilarity index).'}
    t = pd.concat([t, pd.DataFrame([tot])], ignore_index=True).round(2)
    t.to_csv(os.path.join(HERE, f'verification_table_{YEAR}.csv'), index=False)

    y = pd.DataFrame({
        'Year': summ.year,
        'Tax file wage earners (millions)': summ.file_wage_earners_millions,
        'BEA employee jobs (millions)': summ.bea_employees_millions,
        'Mismatch vs BEA, tax file (% of workers)': summ.bea_detail_dissimilarity_file,
        'Mismatch vs BEA, raw CPS (% of workers)': summ.bea_detail_dissimilarity_cps,
        'Mismatch vs BLS, tax file (% of workers)': summ.bls_sector_dissimilarity_file,
        'Mismatch vs BLS, raw CPS (% of workers)': summ.bls_sector_dissimilarity_cps,
        'Correlation with BEA shares, tax file': summ.bea_detail_corr_file,
        'Correlation with BEA shares, raw CPS': summ.bea_detail_corr_cps,
    }).round(3)
    y.to_csv(os.path.join(HERE, 'verification_summary_by_year.csv'), index=False)

    try:
        with pd.ExcelWriter(os.path.join(HERE, 'verification_table.xlsx')) as xw:
            t.to_excel(xw, sheet_name=f'By sector {YEAR}', index=False)
            y.to_excel(xw, sheet_name='Summary by year', index=False)
            pd.DataFrame({'Note': [
                'Tax file: wage earners in the rebuild tax files, by the imputed industry (calibrated to BEA pay).',
                'Raw CPS: CPS ASEC wage earners, same year, before calibration.',
                'BEA employees: NIPA Table 6.4D, full-time and part-time employees (annual average jobs, includes military).',
                'BLS payroll: Current Employment Statistics, all employees, annual average of monthly jobs (excludes military, farms).',
                'Farms, forestry and fishing are left out of the sector table because BLS payroll data does not cover them.',
                'Official numbers count jobs (a second job counts again); the tax file and CPS count people with any wages during the year.',
                'Mismatch = share of workers that would have to change industry to match (dissimilarity index); BEA uses ~60 industries, BLS 20 sectors.',
            ]}).to_excel(xw, sheet_name='Notes', index=False)
            for ws in xw.sheets.values():
                for col in ws.columns:
                    ws.column_dimensions[col[0].column_letter].width = min(60, max(10, max(len(str(c.value or '')) for c in col[:3]) + 2))
    except ImportError:
        print('openpyxl not found: wrote CSVs only')
    pd.set_option('display.width', 300, 'display.max_colwidth', 50)
    print(t.drop(columns=['Why there is a gap']).to_string(index=False))
    print(y.to_string(index=False))


if __name__ == '__main__':
    main()
