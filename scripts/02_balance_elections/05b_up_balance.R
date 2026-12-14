# 05b_up_balance.R
# 2001 Census Village Directory balance tests for Uttar Pradesh 2005-2010
# women's reservation sequences (T-T, T-C, C-T, C-C).
#
# Output: tabs/design_balance_up.tex

library(here)
library(cli)

source(here("scripts/lib/utils.R"))
source(here("scripts/lib/balance.R"))

cli_h1("Uttar Pradesh 2001 Census balance table")

up_balance_vars <- CENSUS_VD_BALANCE_VARS
up_balance_vars[["pc01_vd_p_sch"]] <- "Number of Primary Schools"
up_balance_vars[["pc01_vd_m_sch"]] <- "Number of Middle Schools"

footnote_up <- "T denotes GPs that were reserved for women and C denotes other GPs. All the covariates were taken from the 2001 Census Village Directory.
            N indicates the number of Gram Panchayats. The p-value of the F-statistic is derived from regressions using randomization inference. 
            We also fit a null model and a multinomial model that used all the above covariates to predict the assigned reservation sequence, e.g., T-T, T-C, etc. 
            The p-value of the Likelihood Ratio test is %.2f, which suggests that, inconsistent with random assignment, the complete multinomial model, fits
            better than a null model with no predictors."

run_census_balance(
  shrug_elex_path   = here("data/up/shrug_lgd_up_elex_05_10.parquet"),
  out_file          = here("tabs/design_balance_up.tex"),
  label             = "balance_table_up",
  footnote_template = footnote_up,
  balance_vars      = up_balance_vars
)
