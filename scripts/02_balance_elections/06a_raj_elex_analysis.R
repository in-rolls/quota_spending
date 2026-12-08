# 06a_raj_elex_analysis.R
# Tests whether 2005 women's reservation predicts 2010 women's reservation in
# Rajasthan (all GPs, with district FE, Phase 1 & 2 districts, and within-district
# significance count).
#
# Output: tabs/rand_or_not_2010_on_2005_raj.tex

library(arrow)
library(dplyr)
library(stargazer)
library(cli)
library(here)

source(here("scripts/lib/utils.R"))

# 1. Load linked Rajasthan 2005-2010 MNREGA panel ------------------------------

cli_h1("Rajasthan 2005 -> 2010 reservation independence check")

raj_05_10 <- read_parquet(here("data/raj/mnrega_elex_raj_05_10.parquet"))

# 2. Fit pooled, district-FE, and Phase 1 & 2 regressions ----------------------

rand_or_not    <- lm(female_res_2010 ~ female_res_2005, data = raj_05_10)
rand_or_not_fe <- lm(female_res_2010 ~ female_res_2005 + as.factor(dist_name_new_2010), data = raj_05_10)
rand_or_not_p1 <- lm(
  female_res_2010 ~ female_res_2005,
  data = filter(raj_05_10, phase_1 == 1 | phase_2 == 1)
)

within_district_p <- raj_05_10 |>
  summarise(
    p_value = summary(lm(female_res_2010 ~ female_res_2005))$coefficients["female_res_2005", "Pr(>|t|)"],
    .by     = dist_name_new_2010
  )
n_sig <- sum(within_district_p$p_value < 0.05, na.rm = TRUE)

cli_inform(
  "Rajasthan: N = {format(nrow(raj_05_10), big.mark = ',')} | coef = {sprintf('%.3f', coef(rand_or_not)[['female_res_2005']])} | {n_sig}/{nrow(within_district_p)} districts have p < 0.05"
)

# 3. Export LaTeX table --------------------------------------------------------

custom_stargazer(
  list(rand_or_not, rand_or_not_fe, rand_or_not_p1),
  title            = "Predicting 2010 GP Reservation Status Using the 2005 Reservation Status in Rajasthan.",
  covariate.labels = c("2005", "Constant"),
  column.labels    = c("All", "With District FE", "Phase 1 and 2"),
  omit             = "as\\.factor\\(dist_name_new_2010\\)",
  add.lines        = list(c("District FE", "No", "Yes", "No")),
  label            = "rand_or_no_raj",
  digits           = 2,
  notes            = c("Statistical significance symbols for the constant terms are suppressed.
                     Phase 1 and 2 limits regression to districts covered in the first two phases of MNREGA.
                     Within district regressions yield 1 significant coefficient which is what we expect by chance."),
  out              = here("tabs/rand_or_not_2010_on_2005_raj.tex")
)

cli_alert_success("Wrote {.path tabs/rand_or_not_2010_on_2005_raj.tex}")
