# Do differences in child counts persist after accounting for GP population
# measured before both reservations? Keep the same GPs in both specifications.
library(dplyr)
library(here)
source(here("R/utils.R"))

outcomes <- c(
  "total_childs_aged_0_to_3_years_i" = "Immunized",
  "total_underweight_child_age_unde" = "Underweight",
  "no_of_children_not_attending_sch" = "Out of school",
  "total_childs_aged_0_to_3_years_r" = "Anganwadi",
  "total_minority_children_getting_" = "Scholarships"
)
children <- read_shrug("shrug-antyodaya-csv/antyodaya_shrid.csv.zip",
                       c("shrid2", names(outcomes)))
census <- read_shrug("shrug-vd01-csv/pc01_vd_clean_shrid.csv.zip",
                     c("shrid2", "pc01_vd_t_p"))
linked <- arrow::read_parquet(here("data/up/shrug_lgd_up_elex_05_10.parquet"))
population <- linked |>
  left_join(census, by = "shrid2", relationship = "one-to-one") |>
  summarize(population_2001 = sum(pc01_vd_t_p), .by = local_body_code)
gp <- linked |>
  inner_join(children, by = "shrid2", relationship = "one-to-one") |>
  summarize(across(all_of(names(outcomes)), sum),
            .by = c(local_body_code, female_res_2005, female_res_2010)) |>
  left_join(population, by = "local_body_code", relationship = "one-to-one")
stopifnot(nrow(gp) == 31225L, !anyNA(gp))

compare <- function(outcome, label) {
  bind_rows(lapply(c(FALSE, TRUE), function(adjust) {
    terms <- c("female_res_2005", "female_res_2010", if (adjust) "population_2001")
    model <- lm(reformulate(terms, outcome), data = gp)
    estimate <- lmtest::coeftest(model, vcov. = sandwich::vcovHC(model, type = "HC2"))
    data.frame(
      outcome = label, year = c(2005, 2010), population_adjusted = adjust,
      n = nobs(model), estimate = estimate[2:3, 1], hc2_se = estimate[2:3, 2],
      p = estimate[2:3, 4], row.names = NULL
    )
  }))
}
results <- bind_rows(Map(compare, names(outcomes), unname(outcomes)))
readr::write_csv(results, here("tabs/up_children_population.csv"))
