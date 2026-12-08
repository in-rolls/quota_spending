# 06b_up_elex_analysis.R
# Tests whether 2005 women's reservation predicts 2010 women's reservation in
# Uttar Pradesh (all GPs, with district FE, Phase 1 & 2 districts, and
# within-district significance count).
#
# Output: tabs/rand_or_not_2010_on_2005_up.tex

library(arrow)
library(dplyr)
library(broom)
library(stargazer)
library(cli)
library(here)

source(here("scripts/lib/utils.R"))

# 1. Load linked UP 2005-2010 MNREGA panel -------------------------------------

cli_h1("Uttar Pradesh 2005 -> 2010 reservation independence check")

up_05_10 <- read_parquet(here("data/up/mnrega_elex_up_05_10.parquet"))

# 2. Fit pooled, district-FE, and Phase 1 & 2 regressions ----------------------

rand_or_not    <- lm(female_res_2010 ~ female_res_2005, data = up_05_10)
rand_or_not_fe <- lm(female_res_2010 ~ female_res_2005 + as.factor(district_name_eng_2010), data = up_05_10)
rand_or_not_p1 <- lm(
  female_res_2010 ~ female_res_2005,
  data = filter(up_05_10, phase_1_2005 == 1 | phase_2_2005 == 1)
)

within_district_p <- up_05_10 |>
  group_by(district_name_eng_2010) |>
  group_modify(\(df, key) tidy(lm(female_res_2010 ~ female_res_2005, data = df))) |>
  filter(term == "female_res_2005TRUE") |>
  ungroup()

n_sig <- sum(within_district_p$p.value < 0.05, na.rm = TRUE)

cli_inform(
  "UP: N = {format(nrow(up_05_10), big.mark = ',')} | coef = {sprintf('%.3f', coef(rand_or_not)[['female_res_2005TRUE']])} | {n_sig}/{nrow(within_district_p)} districts have p < 0.05"
)

# 3. Export LaTeX table --------------------------------------------------------

custom_stargazer(
  list(rand_or_not, rand_or_not_fe, rand_or_not_p1),
  title            = "Predicting 2010 GP Reservation Status Using the 2005 Reservation Status in UP.",
  covariate.labels = c("2005", "Constant"),
  column.labels    = c("All", "With District FE", "Phase 1 or 2"),
  label            = "rand_or_no_up",
  digits           = 2,
  notes            = paste0(
    "Statistical significance symbols for the constant terms are suppressed.
                   Phase 1 and 2 limits regression to districts covered in the first two phases of MNREGA.
                   Within district regressions yield ", n_sig,
    " significant coefficients at the 5% level."
  ),
  omit             = "as.factor",
  out              = here("tabs/rand_or_not_2010_on_2005_up.tex")
)

cli_alert_success("Wrote {.path tabs/rand_or_not_2010_on_2005_up.tex}")
