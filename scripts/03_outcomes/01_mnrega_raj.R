# 01_raj_main_mnrega.R
# Main Rajasthan MNREGA regressions (completed projects, ongoing projects,
# expenditure, district-block FE, interaction, Phase 1-2, ST-only, 2005-2020
# extreme/dosage/additive, and single-wave 2010/2015/2020 estimates).
#
# Outputs (13 manuscript tables):
#   - tabs/mnrega_raj_05_10_main.tex
#   - tabs/mnrega_raj_05_10_main_ongoing.tex
#   - tabs/mnrega_raj_05_10_main_comp_expenditure.tex
#   - tabs/mnrega_raj_05_10_main_fe.tex
#   - tabs/mnrega_raj_05_10_main_interaction.tex
#   - tabs/mnrega_raj_05_10_main_phase_1_2.tex
#   - tabs/mnrega_raj_05_10_main_st.tex
#   - tabs/mnrega_raj_05_20_main_extreme.tex
#   - tabs/mnrega_raj_05_20_main_dosage.tex
#   - tabs/mnrega_raj_05_20_main_additive.tex
#   - tabs/mnrega_raj_10_main.tex
#   - tabs/mnrega_raj_15_main.tex
#   - tabs/mnrega_raj_20_main.tex

library(arrow)
library(dplyr)
library(purrr)
library(stargazer)
library(cli)
library(here)

source(here("R/utils.R"))
source(here("R/mnrega.R"))

# 1. Load linked Rajasthan MNREGA panels and compute period totals -------------

cli_h1("Rajasthan MNREGA main regressions")

raj_05_10 <- read_parquet(here("data/raj/mnrega_elex_raj_05_10.parquet")) |>
  add_mnrega_period_totals(list(
    tot_11_14 = "201[1-4]$",
    tot_11_13 = "201[1-3]$"
  )) |>
  mutate(ds_bl = paste(dist_name_2005, samiti_name_2010))

raj_05_20 <- read_parquet(here("data/raj/mnrega_elex_raj_05_20.parquet")) |>
  add_mnrega_period_totals(list(
    tot_11_23 = "20(1[1-9]|2[0-3])$",
    tot_11_13 = "201[1-3]$",
    tot_16_18 = "201[6-8]$",
    tot_21_23 = "202[1-3]$"
  )) |>
  mutate(
    female_res_sum        = rowSums(pick(female_res_2005, female_res_2010, female_res_2015, female_res_2020)),
    female_res_sum_factor = factor(female_res_sum, levels = 0:max(female_res_sum))
  )

cli_inform(
  "Loaded panels: raj_05_10 N = {format(nrow(raj_05_10), big.mark = ',')} | raj_05_20 N = {format(nrow(raj_05_20), big.mark = ',')}"
)

# 2. Shared table labels and notes ---------------------------------------------

COL_LABELS <- c("All", "Rural Roads", "Sanitation", "Water Conservation", "Trad. Water")

main_outcome_caption <- "They are: 
(i) All: The total number of completed projects, including areas not listed here like Fisheries, Drought Proofing, etc.;
(ii) Rural Roads: The number of projects to improve connectivity and roads;
(iii) Sanitation: The number of projects to improve sanitation facilities;
(iv) Water Conservation: The number of projects to improve water conservation;
(v) Trad. Water: The number of projects to maintain traditional water bodies."

comp_cols <- function(suffix, component = "comp_project") {
  paste0(MNREGA_MAIN_FIVE, "_", component, "_", suffix)
}

# 3. 2005-2010 main, ongoing, expenditure, FE, interaction, and subsamples -----

custom_stargazer(
  fit_mnrega_models(raj_05_10, comp_cols("tot_11_14", "comp_project"), "female_res_2005 + female_res_2010"),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2011--2014",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2014.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_10_main.tex")
)

custom_stargazer(
  fit_mnrega_models(raj_05_10, comp_cols("tot_11_14", "ongoing_project"), "female_res_2005 + female_res_2010"),
  title            = "Effects of Reservations on the Number of Ongoing MNREGA Projects, 2011--2014",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_ongoing",
  notes            = paste(
    cons_term,
    "The outcomes are from MNREGA administrative data for years 2011--2014.",
    "They are: 
                     (i) All: The total number of ongoing projects, including areas not listed here like Fisheries, Drought Proofing, etc.;
                     (ii) Rural Roads: The number of projects to improve connectivity and roads;
                     (iii) Sanitation: The number of projects to improve sanitation facilities;
                     (iv) Water Conservation: The number of projects to improve water conservation;
                     (v) Trad. Water: The number of projects to maintain traditional water bodies."
  ),
  out              = here("tabs/mnrega_raj_05_10_main_ongoing.tex")
)

custom_stargazer(
  fit_mnrega_models(raj_05_10, comp_cols("tot_11_14", "comp_expenditure"), "female_res_2005 + female_res_2010"),
  title            = "Effects of Reservations on the Expenditure on Completed MNREGA Projects, 2011-2014",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_expenditure",
  notes            = paste(
    cons_term,
    "The outcomes are from MNREGA administrative data for years 2011--2014; expenditure is in lakh rupees.",
    "They are: 
                     (i) All: The expenditure on all the projects, including areas not listed here like Fisheries, Drought Proofing, etc.;
                     (ii) Rural Roads: The expenditure on projects to improve connectivity and roads;
                     (iii) Sanitation: The expenditure on projects to improve sanitation facilities;
                     (iv) Water Conservation: The expenditure on projects to improve water conservation;
                     (v) Trad. Water: The expenditure on projects to maintain traditional water bodies."
  ),
  out              = here("tabs/mnrega_raj_05_10_main_comp_expenditure.tex")
)

custom_stargazer(
  # A block with one panchayat says nothing about differences within blocks, and
  # leaves the robust standard errors undefined.
  raj_05_10 |>
    filter(n() > 1, .by = ds_bl) |>
    fit_mnrega_models(comp_cols("tot_11_14"), "female_res_2005 + female_res_2010 + ds_bl"),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2011--2014 (With District-Block Fixed Effects)",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("Yes", 5L))),
  label            = "main_mnrega_fe",
  omit             = "^ds_bl",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2014.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_10_main_fe.tex")
)

custom_stargazer(
  fit_mnrega_models(raj_05_10, comp_cols("tot_11_14"), "female_res_2005 * female_res_2010"),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2011--2014. (With Interaction Term).",
  covariate.labels = c("2005", "2010", "2005 * 2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_interaction",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2014.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_10_main_interaction.tex")
)

custom_stargazer(
  fit_mnrega_models(filter(raj_05_10, phase_1 == 1 | phase_2 == 1), comp_cols("tot_11_14"), "female_res_2005 + female_res_2010"),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2011--2014. (Phase 1 and 2 Only.)",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_phase_1_2",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2014.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_10_main_phase_1_2.tex")
)

custom_stargazer(
  fit_mnrega_models(
    filter(raj_05_10, reservation_2005 %in% c("ST", "STW") | reservation_2010 %in% c("ST", "STW")),
    comp_cols("tot_11_14"),
    "female_res_2005 + female_res_2010"
  ),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2011--2014. (ST Only.)",
  covariate.labels = c("2005", "2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_phase_st",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2014.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_10_main_st.tex")
)

# 4. 2005-2020 cumulative (extreme, dosage, additive) --------------------------

custom_stargazer(
  fit_mnrega_models(filter(raj_05_20, case %in% c("1_1_1_1", "0_0_0_0")), comp_cols("tot_21_23"), "case"),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2021--2023.",
  covariate.labels = c("T-T-T-T", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_2011_2023",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2021--2023.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_20_main_extreme.tex")
)

custom_stargazer(
  fit_mnrega_models(raj_05_20, comp_cols("tot_21_23"), "female_res_sum_factor"),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2021--2023.",
  covariate.labels = c("Reserved Once", "Reserved Twice", "Reserved Thrice", "Reserved Four Times", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_2011_2023_dosage",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2021--2023.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_20_main_dosage.tex")
)

custom_stargazer(
  fit_mnrega_models(raj_05_20, comp_cols("tot_21_23"), "female_res_2005 + female_res_2010 + female_res_2015 + female_res_2020"),
  title            = "Effects of Reservations on the Number of Completed MNREGA Projects, 2021--2023.",
  covariate.labels = c("2005", "2010", "2015", "2020", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_2011_2023_additive",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2021--2023.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_05_20_main_additive.tex")
)

# 5. Single-wave regressions (2010, 2015, 2020) --------------------------------

custom_stargazer(
  fit_mnrega_models(raj_05_20, comp_cols("tot_11_13"), "female_res_2010"),
  title            = "Effects of 2010 Reservations on the Number of Completed MNREGA Projects, 2011--2013",
  covariate.labels = c("2010", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_10",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2011--2013.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_10_main.tex")
)

custom_stargazer(
  fit_mnrega_models(raj_05_20, comp_cols("tot_16_18"), "female_res_2015"),
  title            = "Effects of 2015 Reservations on the Number of Completed MNREGA Projects, 2016--2018",
  covariate.labels = c("2015", "Constant"),
  column.labels    = COL_LABELS,
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_15",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2016--2018.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_15_main.tex")
)

custom_stargazer(
  fit_mnrega_models(raj_05_20, comp_cols("tot_21_23"), "female_res_2020"),
  title            = "Effects of 2020 Reservations on the Number of Completed MNREGA Projects, 2021-2023",
  covariate.labels = c("2020", "Constant"),
  column.labels    = c("All", "Rural Roads", "Sanitation", "Water Conservation", "Traditional Water"),
  add.lines        = list(c("Covariates", rep("No", 5L))),
  label            = "main_mnrega_20",
  notes            = paste(cons_term, "The outcomes are from MNREGA administrative data for years 2021--2023.", main_outcome_caption),
  out              = here("tabs/mnrega_raj_20_main.tex")
)

cli_alert_success("Wrote all 13 Rajasthan MNREGA tables")
