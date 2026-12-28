# 05a_raj_balance.R
# 2001 Census Village Directory balance tests for Rajasthan 2005-2010
# women's reservation sequences (T-T, T-C, C-T, C-C).
#
# Output: tabs/design_balance_raj.tex

library(here)
library(cli)

source(here("R/utils.R"))
source(here("R/balance.R"))

cli_h1("Rajasthan 2001 Census balance table")

footnote_raj <- "T denotes GPs that were reserved for women and C denotes other GPs. All the covariates were taken from the 2001 Census Village Directory.
            N indicates the number of Gram Panchayats. Each F-test compares one covariate
            across the four reservation sequences using 1,000 random permutations.
            The multinomial likelihood-ratio test compares all covariates jointly with
            an intercept-only model ($p$ %s)."

run_census_balance(
  shrug_elex_path   = here("data/raj/shrug_lgd_raj_elex_05_10.parquet"),
  out_file          = here("tabs/design_balance_raj.tex"),
  label             = "balance_table_raj",
  footnote_template = footnote_raj
)
