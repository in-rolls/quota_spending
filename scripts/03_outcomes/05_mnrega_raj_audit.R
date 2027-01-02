# Rajasthan MNREGA social audit performance (2020--2024) and completed-project
# effects among GPs with above-average audit verification.
#
# Outputs:
#   - tabs/mnrega_raj_05_20_audit.tex
#   - tabs/mnrega_raj_05_10_audit.tex

library(arrow)
library(cli)
library(dplyr)
library(here)
library(janitor)
library(purrr)
library(readr)
library(stargazer)
library(stringi)

source(here("R/utils.R"))
source(here("R/mnrega.R"))

cli_h1("Rajasthan MNREGA social audits")

# ---------------------------------------------------------------------------
# 1. Load election-MNREGA panel and collapse social audit reports to GP level
# ---------------------------------------------------------------------------

recode_audit_band <- function(x) {
  case_when(
    x == "Less than 25%"       ~ 0,
    x == "Between 25% and 50%" ~ 0.33,
    x == "Between 50% and 75%" ~ 0.66,
    x == "Greater than 75%"    ~ 1,
    TRUE                       ~ NA_real_
  )
}

# The audits name panchayats exactly as the works report does.
audit_name <- function(...) gsub("\\s+", " ", tolower(paste(..., sep = "|")))

mnrega_raj_05_20 <- read_parquet(here("data/raj/mnrega_elex_raj_05_20.parquet")) |>
  mutate(works_name = audit_name(district, block, panchayat)) |>
  add_mnrega_period_totals(windows = list(tot_11_14 = "201[1-4]$"))

mnrega_raj_sa <- read_csv(
  here("data/mnrega/final_audit_results_translit.csv.gz"),
  show_col_types = FALSE
) |>
  filter(state == "RAJASTHAN") |>
  clean_names() |>
  filter(!is.na(panchayat)) |>
  mutate(
    diff_works                    = (total_works - works_verified == 0),
    diff_households               = (total_households - households_verified == 0),
    job_cards_with_people_numeric = recode_audit_band(job_cards_with_people),
    adequate_manpower             = recode_audit_band(
      gpc_personnel_training_is_there_adequate_manpower_to_implement_mgnrega_at_panchayat_level
    ),
    rozgar_diwas                  = case_when(
      gpc_mgnregs_administration_is_rozgar_diwas_was_held_every_month == "Yes" ~ 1,
      gpc_mgnregs_administration_is_rozgar_diwas_was_held_every_month == "No"  ~ 0,
      TRUE                                                                     ~ NA_real_
    ),
    works_name                    = audit_name(district, block, panchayat)
  ) |>
  group_by(works_name) |>
  summarise(
    diff_works                    = mean(diff_works, na.rm = TRUE),
    diff_households               = mean(diff_households, na.rm = TRUE),
    job_cards_with_people_numeric = mean(job_cards_with_people_numeric, na.rm = TRUE),
    adequate_manpower             = mean(adequate_manpower, na.rm = TRUE),
    rozgar_diwas                  = mean(rozgar_diwas, na.rm = TRUE),
    .groups                       = "drop"
  )

comp_outcomes <- paste0(MNREGA_MAIN_FIVE, "_comp_project_tot_11_14")

mnrega_raj_sa_elex <- mnrega_raj_05_20 |>
  select(
    female_res_2005, female_res_2010, female_res_2015, female_res_2020,
    all_of(comp_outcomes),
    works_name
  ) |>
  inner_join(mnrega_raj_sa, by = "works_name")

cli_inform(
  "Matched {format(nrow(mnrega_raj_sa_elex), big.mark = ',')} Rajasthan GPs with social audit records"
)

# ---------------------------------------------------------------------------
# 2. Effects of reservations on social audit performance
# ---------------------------------------------------------------------------

audit_outcomes <- c(
  "diff_works",
  "diff_households",
  "job_cards_with_people_numeric",
  "adequate_manpower",
  "rozgar_diwas"
)

audit_models <- fit_mnrega_models(
  mnrega_raj_sa_elex,
  audit_outcomes,
  "female_res_2005 + female_res_2010 + female_res_2015 + female_res_2020"
)

custom_stargazer(
  audit_models,
  title            = "Effects of Reservations on the Audit Performance.",
  covariate.labels = c("2005", "2010", "2015", "2020", "Constant"),
  column.labels    = c("Works", "Households", "Job Cards", "Adq. Manpower", "Rozgar Diwas"),
  label            = "main_mnrega_audit_res",
  notes            = paste(
    cons_term,
    "The outcomes are from MNREGA social audits from 2020--2024.
                                        All outcomes have been coded to lie between 0 and 1 with 1 reflecting greater 
                                        adherence to procedures or lower discrepancy between the audit and reported amounts.
                                        Works: Are validated number of works the same as reported?;
                                        Households: Are validated number of households the same as reported?;
                                        Job Cards: What percentage of jobs cards are with people?;
                                        Adq. Manpower: Is there adequate manpower to implement MNREGA?;
                                        Rozgar Diwas: Is Rozgar Diwas organized every month?"
  ),
  out              = here("tabs/mnrega_raj_05_20_audit.tex")
)

# ---------------------------------------------------------------------------
# 3. Completed MNREGA projects among GPs with above-average audit verification
# ---------------------------------------------------------------------------

passed_audit <- filter(mnrega_raj_sa_elex, !is.na(diff_works), diff_works > 0.31)
cli_inform(
  "Above-average audit verification (diff_works > 0.31): {format(nrow(passed_audit), big.mark = ',')} GPs"
)

passed_models <- fit_mnrega_models(
  passed_audit,
  comp_outcomes,
  "female_res_2005 + female_res_2010"
)

main_outcome_caption <- "They are: 
(i) All: The total number of completed projects, including areas not listed here like Fisheries, Drought Proofing, etc.;
(ii) Rural Roads: The number of projects to improve connectivity and roads;
(iii) Sanitation: The number of projects to improve sanitation facilities;
(iv) Water Conservation: The number of projects to improve water conservation;
(v) Trad. Water: The number of projects to maintain traditional water bodies."

custom_stargazer(
  passed_models,
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2011--2014 Among Those GPs With Above Average Performance on Audit",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = c("All", "Rural Roads", "Sanitation", "Water Conservation", "Trad. Water"),
  add.lines        = list(c("Covariates", rep("No", 5))),
  label            = "main_mnrega_audit",
  notes            = paste(
    cons_term,
    "The outcomes are from MNREGA administrative data for years 2011--2014.",
    main_outcome_caption
  ),
  out              = here("tabs/mnrega_raj_05_10_audit.tex")
)

cli_alert_success("Wrote Rajasthan social audit tables")
