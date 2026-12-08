# Effects of caste reservations on completed MNREGA projects, Rajasthan, 2011--2014.
#
# Output:
#   - tabs/mnrega_caste_raj_05_10_main.tex

library(arrow)
library(cli)
library(dplyr)
library(here)
library(purrr)
library(stargazer)

source(here("scripts/lib/utils.R"))
source(here("scripts/lib/mnrega.R"))

cli_h1("Rajasthan caste reservations on MNREGA (2011--2014)")

# ---------------------------------------------------------------------------
# 1. Load data and aggregate 2011--2014 outcomes
# ---------------------------------------------------------------------------

mnrega_raj <- read_parquet(here("data/raj/mnrega_elex_raj_05_10.parquet")) |>
  add_mnrega_period_totals(windows = list(tot_11_14 = "201[1-4]$"))

cli_inform("Loaded {format(nrow(mnrega_raj), big.mark = ',')} Rajasthan GPs")

# ---------------------------------------------------------------------------
# 2. Estimate completed-project models and export table
# ---------------------------------------------------------------------------

comp_outcomes <- paste0(MNREGA_MAIN_FIVE, "_comp_project_tot_11_14")
comp_models   <- fit_mnrega_models(
  mnrega_raj,
  comp_outcomes,
  "caste_res_2005 + caste_res_2010"
)

label_mapping <- c(
  "caste_res_2005OBC" = "2005 OBC",
  "caste_res_2005SC"  = "2005 SC",
  "caste_res_2005ST"  = "2005 ST",
  "caste_res_2010OBC" = "2010 OBC",
  "caste_res_2010SC"  = "2010 SC",
  "caste_res_2010ST"  = "2010 ST"
)
cov_labels <- label_mapping[names(coef(comp_models[[1]]))[-1]]

main_outcome_caption <- "They are: 
(i) All: The total number of completed projects, including areas not listed here like Fisheries, Drought Proofing, etc.;
(ii) Rural Roads: The number of projects to improve connectivity and roads;
(iii) Sanitation: The number of projects to improve sanitation facilities;
(iv) Water Conservation: The number of projects to improve water conservation;
(v) Trad. Water: The number of projects to maintain traditional water bodies."

custom_stargazer(
  comp_models,
  title            = "Effects of Caste Reservations on the Number of Completed MNREGA Projects, 2011--2014",
  covariate.labels = cov_labels,
  column.labels    = c("All", "Rural Roads", "Sanitation", "Water Conservation", "Trad. Water"),
  add.lines        = list(c("Covariates", rep("No", 5))),
  label            = "main_caste_mnrega",
  notes            = paste(
    cons_term,
    "The outcomes are from MNREGA administrative data for years 2011--2014.",
    main_outcome_caption
  ),
  out              = here("tabs/mnrega_caste_raj_05_10_main.tex")
)

cli_alert_success("Wrote tabs/mnrega_caste_raj_05_10_main.tex")
