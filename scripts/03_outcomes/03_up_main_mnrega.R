# 03_up_main_mnrega.R
# Main Uttar Pradesh MNREGA completed-project regressions (2011-2014),
# Bose & Das districts subset, and female-reservation compliance table.
#
# Outputs:
#   - tabs/mnrega_up_05_10_main.tex
#   - tabs/mnrega_up_05_10_main_bd_districts.tex
#   - tabs/up_reservation_compliance.tex
#   - output/up_reservation_compliance.csv

library(arrow)
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(stargazer)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/utils.R"))
source(here("scripts/lib/mnrega.R"))

# 1. Load linked UP 2005-2010 MNREGA panel and compute period totals -----------

cli_h1("Uttar Pradesh MNREGA main regressions and compliance")

up_05_10 <- read_parquet(here("data/up/mnrega_elex_up_05_10.parquet"))

stopifnot(
  !anyNA(up_05_10$key_2005),
  !anyDuplicated(up_05_10$key_2005),
  !anyNA(up_05_10$key_2010),
  !anyDuplicated(up_05_10$key_2010),
  !anyNA(up_05_10$gp_res_status_fin_eng_2005),
  !anyNA(up_05_10$gp_res_status_fin_eng_2010)
)

up_05_10 <- up_05_10 |>
  mutate(
    female_res_2005 = grepl("Female", gp_res_status_fin_eng_2005),
    female_res_2010 = grepl("Female", gp_res_status_fin_eng_2010)
  ) |>
  add_mnrega_period_totals(list(tot_11_14 = "201[1-4]$"))

cli_inform("Loaded UP MNREGA panel: N = {format(nrow(up_05_10), big.mark = ',')} GPs")

# 2. Main completed-project regressions (full and Bose-Das districts) ----------

COL_LABELS <- c("All", "Rural Roads", "Sanitation", "Water Conservation", "Trad. Water")
OUTCOMES   <- paste0(MNREGA_MAIN_FIVE, "_comp_project_tot_11_14")

main_outcome_caption <- "They are:
(i) All: The total number of completed projects, including areas not listed here
like Fisheries, Drought Proofing, etc.;
(ii) Rural Roads: The number of projects to improve connectivity and roads;
(iii) Sanitation: The number of projects to improve sanitation facilities;
(iv) Water Conservation: The number of projects to improve water conservation;
(v) Trad. Water: The number of projects to maintain traditional water bodies."

custom_stargazer(
  fit_mnrega_models(up_05_10, OUTCOMES, "female_res_2005 + female_res_2010"),
  title            = paste("Effects of Reservations on the Number of Completed MNREGA Projects,", "2011--2014 (UP)"),
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_up_2005_2010",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2014.", main_outcome_caption),
  out              = here("tabs/mnrega_up_05_10_main.tex")
)

bose_das_sample <- filter(up_05_10, phase_1_bose_2005 == 1 | phase_2_bose_2005 == 1)

custom_stargazer(
  fit_mnrega_models(bose_das_sample, OUTCOMES, "female_res_2005 + female_res_2010"),
  title            = paste("Effects of Reservations on the Number of Completed MNREGA Projects,", "2011--2014 (Bose and Das Districts; UP)"),
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "mnrega_up_bd_districts_05_10",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2014.", main_outcome_caption),
  out              = here("tabs/mnrega_up_05_10_main_bd_districts.tex")
)

# 3. Reservation compliance among reserved GPs with known winner sex -----------

compliance <- up_05_10 |>
  transmute(
    reserved_2005 = female_res_2005,
    reserved_2010 = female_res_2010,
    winner_2005   = cand_sex_fin_2005,
    winner_2010   = cand_sex_fin_2010
  ) |>
  pivot_longer(everything(), names_to = c(".value", "year"), names_pattern = "(.*)_(.*)") |>
  filter(reserved) |>
  mutate(
    female_winner = case_when(
      winner == "महिला" ~ TRUE,
      winner == "पुरुष" ~ FALSE,
      .default = NA
    )
  ) |>
  summarise(
    reserved_gps       = n(),
    female_winners     = sum(female_winner, na.rm = TRUE),
    known_winners      = sum(!is.na(female_winner)),
    missing_winners    = sum(is.na(female_winner)),
    compliance_percent = 100 * female_winners / known_winners,
    .by                = year
  )

stopifnot(all(compliance$reserved_gps == compliance$known_winners + compliance$missing_winners))

for (i in seq_len(nrow(compliance))) {
  r <- compliance[i, ]
  cli_inform(
    "UP {r$year} compliance: {sprintf('%.1f', r$compliance_percent)}% ({format(r$female_winners, big.mark = ',')}/{format(r$known_winners, big.mark = ',')} known; {format(r$missing_winners, big.mark = ',')} missing)"
  )
}

write_csv(compliance, here("output/up_reservation_compliance.csv"))

compliance |>
  select(year, reserved_gps, female_winners, known_winners, missing_winners, compliance_percent) |>
  knitr::kable(
    format      = "latex",
    booktabs    = TRUE,
    digits      = 1,
    col.names   = c("Election", "Reserved GPs", "Female winners", "Known sex", "Missing sex", "Compliance (\\%)"),
    escape      = FALSE,
    format.args = list(big.mark = ","),
    caption     = "Compliance with female reservation in the UP MNREGA sample",
    label       = "up-reservation-compliance"
  ) |>
  kable_styling(font_size = 9, latex_options = "hold_position") |>
  footnote(
    general = paste(
      "Compliance is the percentage of winners recorded as female among",
      "female-reserved panchayats with known winner sex, using the cleaned",
      "election fields. Missing winner sex is excluded from the denominator",
      "and reported separately. The sample comprises panchayats linked to",
      "MNREGA data; these are descriptive rates, not reservation-effect",
      "estimates. Recorded male winners may reflect election-record errors."
    ),
    general_title  = "",
    threeparttable = TRUE
  ) |>
  save_kable(here("tabs/up_reservation_compliance.tex"))

cli_alert_success("Wrote UP MNREGA tables and compliance summary")
