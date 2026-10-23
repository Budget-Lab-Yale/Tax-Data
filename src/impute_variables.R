#--------------------------------------
# impute_variables.R
#
# Models variables not included in PUF
#--------------------------------------

# TODO list for the future
# - improve dependent age imputation
# - vary SSN status by income
# - actually impute pretax contributions
# - higher fidelty wage earnings split for EARNINGS var, including consistent notion of gender/primary status interaction
# - gender based on Saez-Zucman 2016 tabulations


# Shared utilities
source('src/imputations/helpers.R')

# Imputation modules
source('src/imputations/demographics.R')
source('src/imputations/ages.R')
source('src/imputations/ssn.R')
source('src/imputations/earnings_split.R')
# placeholders.R sets divorce_year, which the AGI proxy reads
source('src/imputations/placeholders.R')
# S40 stage 2: calibrate TY2017 filer weights to Pub 1304 once the proxy's
# inputs exist (exact ages, the spouse earnings split, divorce_year) and before
# the modules that benchmark weighted totals to IRS/SOI/NIPA figures (tips,
# QBI wage bill, overtime, consumption PCE), so those totals hold on the
# emitted weights. No later module writes a weight or a proxy input.
source('./src/refit_filers_2017.R')
source('src/imputations/qbi.R')
source('src/imputations/mobility.R')
source('src/imputations/tips.R')
source('src/imputations/overtime.R')
source('src/imputations/auto_loan.R')
source('src/imputations/childcare.R')
source('src/imputations/mortgage.R')
source('src/imputations/consumption.R')
source('src/imputations/capital_gains.R')
source('src/imputations/state_local_tax.R')

# Wealth imputation has moved to Phase 3 (donor-year block, runs at 2022
# base). Add NA placeholders here so the 2017 base PUF has a slot for every
# wealth output var — materialize() will fill them in from module_deltas
# for years >= 2022 and leave NA for earlier years. Output schema is
# wealth_output_vars (value.* / basis.*); the imputation-internal schema
# (wealth_y_vars: kg_*, dc/db split) is renamed inside run_wealth_imputation
# before the result lands here.
source('src/imputations/wealth_schema.R')
for (v in wealth_output_vars) {
  if (!(v %in% names(tax_units))) tax_units[[v]] = NA_real_
}

# Mortality is computed in Phase 3 (mortality_ledger.R) and overwritten
# per year by materialize() via mortality_ledger. Add NA placeholders
# here so the schema is consistent across years even before Phase 3 runs.
for (v in c('q_death1', 'q_death2')) {
  if (!(v %in% names(tax_units))) tax_units[[v]] = NA_real_
}
