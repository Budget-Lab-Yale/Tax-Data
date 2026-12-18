---
title: "Industry variable for the rebuild's tax files"
role: index
workstream: cross-cutting
status: current
updated: 2026-12-18
sot: self
supersedes: []
superseded_by: null
---

# `research/industry/` — an industry for every worker in the rebuild's tax files

Gives each adult with wages or self-employment income in the rebuild's Tax-Simulator files (tax years
2015–2075) an industry, drawn from the CPS ASEC and calibrated to BEA employee counts and pay (wage
earners) and IRS Schedule C returns and net income (the mainly self-employed). It is an add-on step:
it reads the installed rebuild files and writes a side file keyed by record `id`; nothing here feeds
`src/main.R` or `research/rebuild/pipeline/`.

Python (`module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a`, run with
`python3 -P -s`). Scripts use paths relative to this folder, plus the shared CPS/ACS/IRS stores and the
rebuild's scratch install named at the top of each script.

## Contents, in the order the work was done

| Folder / file | What it is |
|---|---|
| `cps_income_by_industry.py` + `cps_income_by_industry_*.csv` | CPS only: is income related to industry? Income by about 20 sectors, every ASEC year (wage, earnings, total income). |
| `cps_industry_mix_by_hh_income.py` + `cps_industry_mix_by_hh_income_quintile.csv` | CPS: industry mix of workers by household-income (HHINCOME) quintile, each year and pooled. |
| `plot_industry_by_quintile.py`, `fig*.png`, `industry_by_quintile_row_pct_pooled.csv` | Charts of the pooled quintile mix by industry and the top-minus-bottom differences. |
| `bea_check/` | Census industry (INDLY, CLASSWLY) → BEA summary I-O crosswalk (`cps_vs_bea.py`), BEA Use-table extract (`bea_summary_2014_2023.csv`), and the CPS-vs-BEA comparison that motivated calibrating. |
| `industry_imputation/` | **The imputation.** `impute_industry.py` (version 2), its targets (`targets/`, from `build_targets.py`), the Slurm array, and per-year checks (`files/checks/`). **Start at [`industry_imputation/README.md`](industry_imputation/README.md).** The per-year output files (`files/industry_<year>.parquet`, ~160 MB) are not committed; rebuild them with `run_years.sbatch`. |
| `employment_check/` | Check against BEA NIPA Table 6.4D employees and BLS CES payroll jobs; `verification_table.xlsx`. |
| `verification2/` | Checks against IRS SOI Schedule C (sole proprietors) and BLS QCEW pay per worker. |
| `verification3/` | Who works where: sex, age and pay by industry against the ACS 2023 and the CPS. |
| `verification_tables.py`, `verification_tables.xlsx`, `verification_tables/` | Every outside check in one workbook, version 1 against version 2. |
| `summary_doc/` | LaTeX summary statistics for 2023 (`industry_summary_2023.pdf` and `.tex`, tables in `tables/`): people by sector, own-earnings quintile mix by sector against the CPS, pay, sex and age, and the verification results. Rebuild with `sbatch build.sbatch` (needs ~16 GB). |
| `draw_noise/` | How much of the 2023 statistics is noise from the random industry draw (200 redraws from the calibrated probabilities). |

## Not committed

- Per-year industry files (`industry_imputation/files/*.parquet`) and the version 1 files.
- Downloaded source data (`*/source_data/`: BEA NIPA, BLS CES and QCEW extracts). The scripts say
  where each came from; `employment_check/` and `verification2/` need them to rerun.
- Logs, LaTeX build files and the `draw_noise/` scratch rerun.
