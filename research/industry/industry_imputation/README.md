---
title: "Industry imputation for the rebuild's tax files (version 2)"
role: method
workstream: cross-cutting
status: current
updated: 2026-12-18
sot: self
supersedes: []
superseded_by: null
---

# Industry for workers in the rebuild's tax files (version 2)

`impute_industry.py` gives each adult with wages or self-employment income in the
rebuild's installed Tax-Simulator files (1 Dec 2026 install, tax years 2015–2075)
an industry drawn from the CPS ASEC. The draw is calibrated to official totals:
- **Wage earners:** their count and their wages by industry match BEA's employee
  counts (Table 6.4D) and BEA's compensation of employees. Average pay per
  industry therefore comes out right as well.
- **People whose main work is self-employment, with Schedule C income:** their
  count and their Schedule C income by sector match IRS SOI's nonfarm
  sole-proprietorship returns and net income.

## Use

Join `files/industry_<year>.parquet` to `tax_units_<year>.parquet` on `id`.

| column | meaning |
|---|---|
| `id` | the tax file's record id |
| `industry1` | primary filer's industry: a BEA summary Input-Output code (e.g. `23` construction, `5415` computer systems design, `GSLG` state and local general government). Null if the filer has no wages and no self-employment income. |
| `industry2` | the spouse's industry, coded the same way |

Code names are in `../bea_check/bea_summary_2014_2023.csv` (`bea_code`, `bea_name`).
There are 69 codes. BEA's Housing (`HS`) and Funds, trusts and other financial
vehicles (`525`) have no workers in the CPS, so they never appear.

Version 1 was calibrated to BEA compensation only, and
squeezed pay differences between industries. Neither the version 1 files (`files_v1/`) nor the
current per-year files (`files/*.parquet`) are committed to git; `files/checks/` is.

## How it is built

1. **Crosswalk.** Each CPS worker's Census industry (INDLY, longest job last year)
   and class of worker (CLASSWLY) are mapped to a BEA summary code by
   `../bea_check/cps_vs_bea.py`. Government workers go to BEA's government
   industries.
2. **CPS pool.** Each tax year uses CPS income years Y−1 to Y+1. Years after 2024
   use 2023–2025.
3. **Cells**, built the same way in the CPS and the tax file:
   - earner type
   - wage decile, ranked within each source
   - for self-employment only: a loss band or one of three income bands
   - age band
   - sex
   - married or not

   A cell with fewer than 50 CPS cases falls back to a coarser cell. Each person's
   starting odds are the CPS industry mix in their cell. A person flagged
   `tips_lh = 1` can only get 711AS, 713, 721 or 722.
4. **Three groups:**
   - **Wage earners:** wages > 0 and wages ≥ self-employment income.
   - **Mainly self-employed with Schedule C:** no wages, or self-employment
     income > wages, and Schedule C income ≠ 0.
   - **Other mainly self-employed:** farm or partnership income only. They keep
     the CPS odds.
5. **Two-target calibration** (`calibrate_two`). The odds become
   P(industry) × exp(a + b × income), with a and b chosen for each industry or
   group:
   - **Wage earners:** a matches BEA employee shares by Table 6.4D line (real
     estate is one line; federal defense and nondefense share one line). b
     matches BEA compensation shares by industry, using wages.
   - **Mainly self-employed with Schedule C:** a matches IRS returns shares and
     b matches IRS net-income shares, across 18 nonfarm sectors, using Schedule
     C income. Farms and government are held at their CPS shares.

   This is a maximum-entropy calibration solved with L-BFGS. Moment errors are
   below 1e-6 in every year. Years after 2023 hold BEA's and IRS's 2023
   figures.
6. **Draw.** Each person's draw comes from a hash of (year, record id, person), so
   rerunning gives the same answer.

The targets are in `targets/`, written by `build_targets.py`:
- `bea_employees.csv`: BEA Table 6.4D, 2014–2023.
- `soi_schedule_c.csv`: IRS SOI sole-proprietorship Table 1, 2015–2023.

BEA compensation is read from `../bea_check/bea_summary_2014_2023.csv`.

## Run

One year takes about 6 minutes and 3 GB:

```
module purge; module load Arrow/17.0.0-gfbf-2024a; module load matplotlib/3.9.2-gfbf-2024a
python3 -P -s impute_industry.py 2019
sbatch run_years.sbatch        # all years 2015-2075 as a Slurm array (logs in logs/)
```

When the array finishes, combine the per-year summaries with
`impute_industry.combine_summaries()`.

## Checks

- `files/checks/`, for each year:
  - `check_wage_<year>.csv`: wages by code
  - `check_employees_<year>.csv`: workers by BEA 6.4D line
  - `check_schedule_c_<year>.csv`: the self-employed by IRS sector
  - `summary.csv`: one row per year, with solver status and every gap before calibration and after the draw
- `../verification_tables.xlsx`: every outside check, version 1 against version
  2. It covers BEA employees, BLS payroll jobs, QCEW pay per worker, IRS
  Schedule C, and sex, age and pay by industry against ACS 2023 and the CPS.

## Known limits

- **One industry per person.** It is the industry of the longest job, as in the
  CPS. Official counts are jobs, so retail and food service look a little
  smaller in the file than in the BLS counts, because second jobs are missing.
- **BEA compensation includes benefits.** Industries with generous benefits,
  mainly government, get slightly more wages than a wages-only benchmark would
  give them.
- **Side businesses aren't calibrated.** Wage earners' side businesses keep the
  industry of their job. So everyone with Schedule C income, taken together,
  still differs from IRS's return mix by about 11–12%. The mainly self-employed
  match within 1–2%.
- **The file's age mix differs from the surveys.** It has fewer workers under
  25 (12.3% in 2023, against 14.7% in the ACS) and more aged 55 and over (26.6%
  against 23.5%). This shows up as age gaps in most industries, and it comes
  from the tax file itself, not from the industry draw.
- **Military and farms look off by age.** The CPS has few military members, so
  the file's federal defense workers are older than the ACS's. The file's farm
  workers are mostly older farm owners.
- **Small industries are noisy.** Pipelines, oil and gas, textiles and water
  transport have noisy sex mixes and pay.
