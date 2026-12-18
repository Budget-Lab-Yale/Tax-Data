"""
One workbook with every verification of the imputed industries: verification_tables.xlsx (and CSVs in
verification_tables/). Reads the check outputs:
  employment_check/   BEA employees, BLS payroll jobs           (v1 results in employment_check/v1_results)
  verification2/      IRS Schedule C, QCEW pay per worker        (v1 results in verification2/v1_results)
  verification3/      sex, age, pay distribution vs ACS 2023 and CPS (version 2 only)

Run: module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
     PYTHONPATH=<dir with openpyxl>:$PYTHONPATH python3 -P -s verification_tables.py
"""
import os

import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, 'verification_tables')
Y = 2023


def rd(*p, **kw):
    return pd.read_csv(os.path.join(HERE, *p), **kw)


def main():
    os.makedirs(OUT, exist_ok=True)
    e1, e2 = rd('employment_check', 'v1_results', 'check_summary_by_year.csv'), rd('employment_check', 'check_summary_by_year.csv')
    q1, q2 = rd('verification2', 'v1_results', 'check_qcew_summary_by_year.csv'), rd('verification2', 'check_qcew_summary_by_year.csv')
    s1, s2 = rd('verification2', 'v1_results', 'check_soi_summary_by_year.csv'), rd('verification2', 'check_soi_summary_by_year.csv')
    d = rd('verification3', 'check_demographics_summary.csv')

    def row(check, measure, v1, v2, better, note=''):
        return {'Check': check, 'Measure (2023)': measure, 'Version 1': v1, 'Version 2 (current)': v2,
                'Better is': better, 'Note': note}
    g = lambda df, c: float(df.loc[df.year == Y, c].iloc[0])
    acs = d[(d.benchmark == 'acs') & (d.year == Y)].iloc[0]
    cps = d[(d.benchmark == 'cps') & (d.year == Y)].iloc[0]
    ov = pd.DataFrame([
        row('BEA employees (Table 6.4D)', 'Mismatch in industry mix of wage earners, % of workers', g(e1, 'bea_detail_dissimilarity_file'), g(e2, 'bea_detail_dissimilarity_file'), 'lower', '~60 industries; raw CPS: %.1f' % g(e2, 'bea_detail_dissimilarity_cps')),
        row('BEA employees (Table 6.4D)', 'Correlation of industry shares', g(e1, 'bea_detail_corr_file'), g(e2, 'bea_detail_corr_file'), 'higher'),
        row('BLS payroll jobs (CES)', 'Mismatch in sector mix of wage earners, % of workers', g(e1, 'bls_sector_dissimilarity_file'), g(e2, 'bls_sector_dissimilarity_file'), 'lower', '20 sectors; BLS counts jobs and excludes the military; raw CPS: %.1f' % g(e2, 'bls_sector_dissimilarity_cps')),
        row('QCEW pay per worker', 'Correlation of relative pay by industry', g(q1, 'corr_pay_index'), g(q2, 'corr_pay_index'), 'higher', 'relative pay = industry average / all-industry average'),
        row('QCEW pay per worker', 'Average error in relative pay, % (job-weighted)', g(q1, 'job_weighted_mean_abs_pct_error_pay_index'), g(q2, 'job_weighted_mean_abs_pct_error_pay_index'), 'lower'),
        row('QCEW pay per worker', 'Industries with relative pay within 10% (of 68)', g(q1, 'industries_pay_index_within_10pct'), g(q2, 'industries_pay_index_within_10pct'), 'higher'),
        row('QCEW pay per worker', 'Mismatch in worker mix vs QCEW jobs, % of workers', g(q1, 'dissimilarity_workers_vs_qcew_jobs'), g(q2, 'dissimilarity_workers_vs_qcew_jobs'), 'lower'),
        row('IRS Schedule C (SOI)', 'Mismatch in sector mix, mainly self-employed, % of people', g(s1, 'dissimilarity_people_main_vs_soi_returns'), g(s2, 'dissimilarity_people_main_vs_soi_returns'), 'lower', '18 nonfarm sectors; IRS counts returns'),
        row('IRS Schedule C (SOI)', 'Mismatch in Schedule C income by sector, mainly self-employed, %', g(s1, 'dissimilarity_income_main_vs_soi'), g(s2, 'dissimilarity_income_main_vs_soi'), 'lower'),
        row('IRS Schedule C (SOI)', 'Mismatch in sector mix, everyone with Schedule C income, % of people', g(s1, 'dissimilarity_people_all_vs_soi_returns'), g(s2, 'dissimilarity_people_all_vs_soi_returns'), 'lower', 'includes wage earners with side businesses, whose industry is their job'),
        row('ACS 2023: who works where', 'Share women: average gap by industry, points', None, acs.women_mean_abs_gap_pts, 'lower', 'vs CPS: %.1f' % cps.women_mean_abs_gap_pts),
        row('ACS 2023: who works where', 'Share under 25: average gap by industry, points', None, acs.age_under25_mean_abs_gap_pts, 'lower', 'the whole file has fewer under-25 workers (12.3%) than the ACS (14.7%)'),
        row('ACS 2023: who works where', 'Share 55+: average gap by industry, points', None, acs.age_55plus_mean_abs_gap_pts, 'lower', 'the whole file has more 55+ workers (26.6%) than the ACS (23.5%)'),
        row('ACS 2023: who works where', 'Median-wage index: average error by industry, %', None, acs.median_index_mean_abs_pct_error, 'lower', 'vs CPS: %.1f' % cps.median_index_mean_abs_pct_error),
        row('ACS 2023: who works where', 'Industries with median-wage index within 10% (of 69)', None, acs.industries_median_index_within_10pct, 'higher'),
    ]).round(3)

    soi = rd('verification2', 'check_soi_sole_prop_by_sector.csv')
    soi1 = rd('verification2', 'v1_results', 'check_soi_sole_prop_by_sector.csv')
    soi = soi[soi.year == Y].merge(soi1[soi1.year == Y][['soi_sector', 'file_main_people_share_pct', 'file_main_income_share_pct']],
                                   on='soi_sector', suffixes=('', '_v1'))
    soi_t = pd.DataFrame({
        'Sector (IRS)': soi.soi_sector, 'IRS returns share (%)': soi.soi_returns_share_pct,
        'File share, v1 (%)': soi.file_main_people_share_pct_v1, 'File share, v2 (%)': soi.file_main_people_share_pct,
        'IRS net income share (%)': soi.soi_income_share_pct,
        'File income share, v1 (%)': soi.file_main_income_share_pct_v1, 'File income share, v2 (%)': soi.file_main_income_share_pct,
    }).round(2)

    q = rd('verification2', 'check_qcew_pay_by_industry.csv', dtype={'bea_code': str})
    qv1 = rd('verification2', 'v1_results', 'check_qcew_pay_by_industry.csv', dtype={'bea_code': str})
    q = q[q.year == Y].merge(qv1[qv1.year == Y][['bea_code', 'file_pay_index', 'file_worker_share_pct']], on='bea_code',
                             suffixes=('', '_v1'))
    q = q[q.annual_avg_emplvl > 0].sort_values('qcew_pay_index', ascending=False)
    q_t = pd.DataFrame({
        'BEA code': q.bea_code, 'Industry': q.bea_name,
        'QCEW average pay ($)': q.qcew_avg_pay, 'File average wage ($)': q.file_avg_wage,
        'QCEW relative pay': q.qcew_pay_index, 'File relative pay, v1': q.file_pay_index_v1, 'File relative pay, v2': q.file_pay_index,
        'QCEW job share (%)': q.qcew_job_share_pct, 'File worker share, v1 (%)': q.file_worker_share_pct_v1,
        'File worker share, v2 (%)': q.file_worker_share_pct,
    }).round(2)

    dm = rd('verification3', 'check_demographics_by_industry.csv', dtype={'bea_code': str})
    dm = dm[(dm.benchmark == 'acs') & (dm.year == Y)].sort_values('worker_share_pct_acs', ascending=False)
    d_t = pd.DataFrame({
        'BEA code': dm.bea_code, 'Industry': dm.bea_name,
        'Worker share, file (%)': dm.worker_share_pct_file, 'Worker share, ACS (%)': dm.worker_share_pct_acs,
        'Women, file (%)': dm.women_pct_file, 'Women, ACS (%)': dm.women_pct_acs,
        'Under 25, file (%)': dm.age_under25_pct_file, 'Under 25, ACS (%)': dm.age_under25_pct_acs,
        '55+, file (%)': dm.age_55plus_pct_file, '55+, ACS (%)': dm.age_55plus_pct_acs,
        'Median wage, file ($)': dm.wage_median_file, 'Median wage, ACS ($)': dm.wage_median_acs,
        'P25 wage, file ($)': dm.wage_p25_file, 'P25 wage, ACS ($)': dm.wage_p25_acs,
        'P75 wage, file ($)': dm.wage_p75_file, 'P75 wage, ACS ($)': dm.wage_p75_acs,
        'Median-wage index, file / ACS': dm.median_index_ratio, 'ACS sample': dm.n_sample_acs,
    }).round(2)

    years = pd.DataFrame({'Year': e2.year,
                          'BEA employees mismatch v1': e1.bea_detail_dissimilarity_file, 'BEA employees mismatch v2': e2.bea_detail_dissimilarity_file,
                          'BLS sectors mismatch v1': e1.bls_sector_dissimilarity_file, 'BLS sectors mismatch v2': e2.bls_sector_dissimilarity_file,
                          'QCEW relative pay corr v1': q1.corr_pay_index, 'QCEW relative pay corr v2': q2.corr_pay_index,
                          'QCEW pay error % v1': q1.job_weighted_mean_abs_pct_error_pay_index, 'QCEW pay error % v2': q2.job_weighted_mean_abs_pct_error_pay_index,
                          'IRS sector mismatch (main SE) v1': s1.dissimilarity_people_main_vs_soi_returns, 'IRS sector mismatch (main SE) v2': s2.dissimilarity_people_main_vs_soi_returns,
                          'IRS income mismatch (main SE) v1': s1.dissimilarity_income_main_vs_soi, 'IRS income mismatch (main SE) v2': s2.dissimilarity_income_main_vs_soi}).round(3)
    cpsd = d[d.benchmark == 'cps'][['year', 'women_mean_abs_gap_pts', 'age_under25_mean_abs_gap_pts', 'age_55plus_mean_abs_gap_pts',
                                    'median_index_mean_abs_pct_error', 'median_index_corr']].round(3)
    cpsd.columns = ['Year', 'Women gap vs CPS (pts)', 'Under-25 gap vs CPS (pts)', '55+ gap vs CPS (pts)',
                    'Median-wage index error vs CPS (%)', 'Median-wage index corr vs CPS']
    years = years.merge(cpsd, on='Year')

    notes = pd.DataFrame({'Note': [
        'Version 1: industry drawn from the CPS, calibrated so wages by industry match BEA compensation (one factor per industry).',
        'Version 2 (current): wage earners calibrated to BEA employees AND BEA compensation by industry (so average pay per industry is right); '
        'people whose main work is self-employment with Schedule C income calibrated to IRS Schedule C returns AND net income by sector.',
        'Mismatch = share of workers (or income) that would have to change industry to match the benchmark (dissimilarity index).',
        'Relative pay = industry average (or median) pay divided by the all-industry average (median) of the same source; removes concept '
        'differences in levels (QCEW: wages per average job; file: wages per person with any wages).',
        'Official counts are jobs (a second job counts again); the file counts people, each in one industry (longest job).',
        'ACS 2023: 1.76 million workers; industry is the current or most recent job; income is the 12 months before the interview.',
        'BEA and IRS figures are the calibration targets of version 2, so their gaps after calibration only show draw noise; BLS, QCEW, ACS '
        'and the CPS demographics are independent checks.',
    ]})

    sheets = {'Overview 2023': ov, 'By year': years, 'IRS Schedule C 2023': soi_t, 'QCEW pay 2023': q_t,
              'ACS who works where 2023': d_t, 'Notes': notes}
    for n, t in sheets.items():
        t.to_csv(os.path.join(OUT, n.lower().replace(' ', '_') + '.csv'), index=False)
    with pd.ExcelWriter(os.path.join(HERE, 'verification_tables.xlsx')) as xw:
        for n, t in sheets.items():
            t.to_excel(xw, sheet_name=n[:31], index=False)
            ws = xw.sheets[n[:31]]
            ws.freeze_panes = 'B2'
            for col in ws.columns:
                width = max(len(str(c.value or '')) for c in col[:40])
                ws.column_dimensions[col[0].column_letter].width = min(70, max(10, width + 2))
    pd.set_option('display.width', 250, 'display.max_colwidth', 70)
    print(ov.drop(columns=['Note']).to_string(index=False))


if __name__ == '__main__':
    main()
