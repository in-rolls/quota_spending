# Validation of Rajasthan MNREGA panel: inter-period correlations of ongoing
# projects (2011--2013, 2016--2018, 2021--2023) and 100-GP random sample for
# manual comparison against online social audit reports.
#
# Outputs:
#   - tabs/mnrega_corr_over_time.tex
#   - data/mnrega/audit_mnrega_2022.csv

library(arrow)
library(cli)
library(dplyr)
library(here)
library(kableExtra)
library(knitr)
library(purrr)
library(tidyr)

source(here("R/utils.R"))
source(here("R/mnrega.R"))

cli_h1("Rajasthan MNREGA validation")

# ---------------------------------------------------------------------------
# 1. Load 2005--2020 panel and sum three-year windows
# ---------------------------------------------------------------------------

mnrega_raj_05_20 <- read_parquet(here("data/raj/mnrega_elex_raj_05_20.parquet")) |>
  add_mnrega_period_totals(
    windows = list(
      tot_11_13 = "201[1-3]$",
      tot_16_18 = "201[6-8]$",
      tot_21_23 = "202[1-3]$"
    )
  )

cli_inform("Loaded {format(nrow(mnrega_raj_05_20), big.mark = ',')} Rajasthan GPs (2005--2020)")

# ---------------------------------------------------------------------------
# 2. Inter-period correlations of ongoing projects
# ---------------------------------------------------------------------------

time_periods <- c("11_13", "16_18", "21_23")

compute_period_correlations <- function(base_name) {
  cols <- paste0(base_name, "_ongoing_project_tot_", time_periods)
  selected <- mnrega_raj_05_20 |>
    select(all_of(cols)) |>
    drop_na() |>
    select(where(\(x) sd(x, na.rm = TRUE) > 0))

  if (ncol(selected) < 2L) {
    return(data.frame(
      Var1 = character(),
      Var2 = character(),
      Freq = numeric(),
      base = base_name
    ))
  }

  cor_upper <- cor(selected, use = "complete.obs")
  cor_upper[lower.tri(cor_upper, diag = TRUE)] <- NA

  as.data.frame(as.table(cor_upper)) |>
    filter(!is.na(Freq)) |>
    mutate(base = base_name)
}

label_dict <- c(
  "total_ongoing_project_tot_11_13"          = "Total Ongoing Projects (2011-2013)",
  "total_ongoing_project_tot_16_18"          = "Total Ongoing Projects (2016-2018)",
  "total_ongoing_project_tot_21_23"          = "Total Ongoing Projects (2021-2023)",
  "connectivity_ongoing_project_tot_11_13"   = "Connectivity Projects (2011-2013)",
  "connectivity_ongoing_project_tot_16_18"   = "Connectivity Projects (2016-2018)",
  "connectivity_ongoing_project_tot_21_23"   = "Connectivity Projects (2021-2023)",
  "sanitation_ongoing_project_tot_11_13"     = "Sanitation Projects (2011-2013)",
  "sanitation_ongoing_project_tot_16_18"     = "Sanitation Projects (2016-2018)",
  "sanitation_ongoing_project_tot_21_23"     = "Sanitation Projects (2021-2023)",
  "water_conserve_ongoing_project_tot_11_13" = "Water Conservation Projects (2011-2013)",
  "water_conserve_ongoing_project_tot_16_18" = "Water Conservation Projects (2016-2018)",
  "water_conserve_ongoing_project_tot_21_23" = "Water Conservation Projects (2021-2023)",
  "water_trad_ongoing_project_tot_11_13"     = "Traditional Water Projects (2011-2013)",
  "water_trad_ongoing_project_tot_16_18"     = "Traditional Water Projects (2016-2018)",
  "water_trad_ongoing_project_tot_21_23"     = "Traditional Water Projects (2021-2023)",
  "drinking_water_ongoing_project_tot_11_13" = "Drinking Water Projects (2011-2013)",
  "drinking_water_ongoing_project_tot_16_18" = "Drinking Water Projects (2016-2018)",
  "drinking_water_ongoing_project_tot_21_23" = "Drinking Water Projects (2021-2023)"
)

formatted_corr <- map_df(MNREGA_OUTCOME_BASES, compute_period_correlations) |>
  mutate(
    Var1 = label_dict[Var1],
    Var2 = label_dict[Var2]
  ) |>
  arrange(base, desc(Freq)) |>
  mutate(across(where(is.numeric), \(x) round(x, 2))) |>
  select(-base)

formatted_corr |>
  kable(
    caption   = "Correlation of Ongoing Projects Across Different Time Periods",
    col.names = c("Variable 1", "Variable 2", "Correlation"),
    format    = "latex",
    booktabs  = TRUE,
    digits    = 3
  ) |>
  kable_styling(
    position      = "center",
    latex_options = c("hold_position"),
    font_size     = 6
  ) |>
  save_kable(here("tabs/mnrega_corr_over_time.tex"))

cli_alert_success("Wrote tabs/mnrega_corr_over_time.tex ({nrow(formatted_corr)} pairs)")

# ---------------------------------------------------------------------------
# 3. 100-GP random sample for manual online social audit comparison
# ---------------------------------------------------------------------------

# The sampled panchayats were compared with the audits by hand, so a sample that
# exists is kept.
audit_sample <- here("data/mnrega/audit_mnrega_2022.csv")
if (!file.exists(audit_sample)) {
  set.seed(31415)
  sampled_df <- mnrega_raj_05_20[sample(nrow(mnrega_raj_05_20), size = 100), ]
  cols_2022  <- colnames(mnrega_raj_05_20)[grepl("2022", colnames(mnrega_raj_05_20))]

  write.csv(
    sampled_df[, c("district_2020", "ps_2020", "gp_2020", cols_2022)],
    file = audit_sample
  )

  cli_alert_success("Wrote data/mnrega/audit_mnrega_2022.csv (100 sampled GPs)")
}
