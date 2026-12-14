# Effects of women's reservations on MNREGA demand for work and women's
# employment (Bose & Das outcomes), Uttar Pradesh, 2011--2014.
#
# Outputs:
#   - tabs/mnrega_up_05_10_main_bose.tex
#   - tabs/mnrega_up_05_10_main_bose_phase_1_2_bd.tex

library(arrow)
library(cli)
library(dplyr)
library(here)
library(purrr)
library(stargazer)

source(here("scripts/lib/utils.R"))
source(here("scripts/lib/mnrega.R"))

cli_h1("Uttar Pradesh MNREGA Bose & Das outcomes (2011--2014)")

# ---------------------------------------------------------------------------
# 1. Load data and aggregate 2011--2014 outcomes
# ---------------------------------------------------------------------------

bd_outcomes <- c(
  "number_of_jobcards_issued",
  "registered_workers_total_workers",
  "registered_workers_women"
)

mnrega_up <- read_parquet(here("data/up/mnrega_elex_up_05_10.parquet")) |>
  mutate(
    female_res_2005 = grepl("Female", gp_res_status_fin_eng_2005),
    female_res_2010 = grepl("Female", gp_res_status_fin_eng_2010)
  ) |>
  add_mnrega_period_totals(
    windows       = list(tot_11_14 = "201[1-4]$"),
    column_groups = bd_outcomes
  )

cli_inform("Loaded {format(nrow(mnrega_up), big.mark = ',')} Uttar Pradesh GPs")

# ---------------------------------------------------------------------------
# 2. All-UP level and log(+1) specifications
# ---------------------------------------------------------------------------

mod_cols <- paste0(bd_outcomes, "_tot_11_14")
rhs      <- "female_res_2005 + female_res_2010"

fit_log_bd <- function(df) {
  set_names(mod_cols) |>
    map(\(y) lm(as.formula(paste("log(", y, "+ 1) ~", rhs)), data = df))
}

level_models <- fit_mnrega_models(mnrega_up, mod_cols, rhs)
log_models   <- fit_log_bd(mnrega_up)

custom_stargazer(
  list(level_models, log_models),
  title            = "Effects of Reservations on Demand for Work and Women Employment via MNREGA, 2011--2014 (UP)",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = c(
    "Tot. Jobcards", "Reg. Workers", "Reg. Women",
    "Log Tot. Jobcards", "Log Reg. Workers", "Log Reg. Women"
  ),
  add.lines        = list(c("Covariates", rep("No", 6))),
  label            = "mnrega_main_up",
  notes            = paste(
    cons_term,
    "The outcomes are from administrative data for MNREGA for years 2011--2014. The outcomes are: 
                     (i) The number of Jobcards; 
                     (ii) The number of registered workers;
                     (iii) The number of registered workers who are women."
  ),
  out              = "tabs/mnrega_up_05_10_main_bose.tex",
  float.env        = "sidewaystable"
)

# ---------------------------------------------------------------------------
# 3. Bose & Das Phase 1 and Phase 2 district subsamples
# ---------------------------------------------------------------------------

p1_bd <- filter(mnrega_up, phase_1_bose_2005 == 1)
p2_bd <- filter(mnrega_up, phase_2_bose_2005 == 1)

cli_inform(
  "Phase 1: {format(nrow(p1_bd), big.mark = ',')} GPs | Phase 2: {format(nrow(p2_bd), big.mark = ',')} GPs"
)

p1_models <- fit_log_bd(p1_bd)
p2_models <- fit_log_bd(p2_bd)

custom_stargazer(
  c(p1_models, p2_models),
  title            = "Effects of Reservations on Demand for Work and Women Employment via MNREGA, 2011-2014;
          Phase 1 and 2, Bose and Das Districts (UP)",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = c(
    "Ph. 1 Jobcards", "Ph. 1 Workers", "Ph. 1 Women",
    "Ph. 2 Jobcards", "Ph. 2 Workers", "Ph. 2 Women"
  ),
  add.lines        = list(c("Covariates", rep("No", 6))),
  label            = "mnrega_main_up_bd",
  digits           = 2,
  notes            = paste(
    cons_term,
    "The outcomes are from administrative data for MNREGA for years 2011--2014. 
                     Phase 1 and 2 refer to the districts covered in the respective phases of MNREGA. The outcomes are: 
                     (i) The number of Jobcards; 
                     (ii) The number of registered workers;
                     (iii) The number of registered workers who are women."
  ),
  out              = "tabs/mnrega_up_05_10_main_bose_phase_1_2_bd.tex",
  float.env        = "sidewaystable"
)

cli_alert_success("Wrote UP Bose & Das tables")
