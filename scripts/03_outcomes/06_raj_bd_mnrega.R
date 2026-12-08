# Effects of women's reservations on MNREGA demand for work and women's
# employment (Bose & Das outcomes), Rajasthan, 2011--2014.
#
# Output:
#   - tabs/mnrega_raj_05_10_main_bose.tex

library(arrow)
library(cli)
library(dplyr)
library(here)
library(purrr)
library(stargazer)

source(here("scripts/lib/utils.R"))
source(here("scripts/lib/mnrega.R"))

cli_h1("Rajasthan MNREGA Bose & Das outcomes (2011--2014)")

# ---------------------------------------------------------------------------
# 1. Load data and aggregate 2011--2014 outcomes
# ---------------------------------------------------------------------------

bd_outcomes <- c(
  "number_of_jobcards_issued",
  "registered_workers_total_workers",
  "registered_workers_women"
)

mnrega_raj <- read_parquet(here("data/raj/mnrega_elex_raj_05_10.parquet")) |>
  add_mnrega_period_totals(
    windows       = list(tot_11_14 = "201[1-4]$"),
    column_groups = bd_outcomes
  )

cli_inform("Loaded {format(nrow(mnrega_raj), big.mark = ',')} Rajasthan GPs")

# ---------------------------------------------------------------------------
# 2. Estimate level and log(+1) specifications and export table
# ---------------------------------------------------------------------------

mod_cols <- paste0(bd_outcomes, "_tot_11_14")
rhs      <- "female_res_2005 + female_res_2010"

level_models <- fit_mnrega_models(mnrega_raj, mod_cols, rhs)
log_models   <- set_names(mod_cols) |>
  map(\(y) lm(as.formula(paste("log(", y, "+ 1) ~", rhs)), data = mnrega_raj))

custom_stargazer(
  list(level_models, log_models),
  title            = "Effects of Reservations on Demand for Work and Women Employment via MNREGA, 2011--2014",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = c(
    "Tot. Jobcards", "Reg. Workers", "Reg. Women",
    "Log Tot. Jobcards", "Log Reg. Workers", "Log Reg. Women"
  ),
  add.lines        = list(c("Covariates", rep("No", 6))),
  label            = "mnrega_main_raj_bose",
  notes            = paste(
    cons_term,
    "The outcomes are from administrative data for MNREGA for years 2011--2014. 
                           The outcomes are: 
                     (i) The number of Jobcards; 
                     (ii) The number of registered workers;
                     (iii) The number of registered workers who are women."
  ),
  out              = "tabs/mnrega_raj_05_10_main_bose.tex",
  float.env        = "sidewaystable"
)

cli_alert_success("Wrote tabs/mnrega_raj_05_10_main_bose.tex")
