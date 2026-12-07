# Which studies re-test Chattopadhyay and Duflo's core estimand, and which
# extend the programme instead (new outcomes, settings, mechanisms)?
#
# The core estimand: the effect of reserving the GP headship for a woman on the
# provision of drinking water and roads, estimated on GP-level data. A study
# "re-tests" it if it reports such an estimate. We also record whether it does
# so in CD's states, on new data, and whether its authors overlap with CD's.

library(tidyverse)
library(here)

source(here("review", "scripts", "meta.R"))

cd_goods <- c("drinking_water", "roads")
cd_states <- "West Bengal|Rajasthan|Birbhum|Udaipur"

authorship <- read_yaml_table(file.path(data_dir, "authorship.yaml"))

replication_census <- function(codings = read_codings()) {
  est <- tidy_estimates(codings)
  mech <- tidy_mechanisms(codings)
  meta <- tidy_meta(codings)
  retests <- est |>
    filter(estimand == "provision", outcome_family %in% cd_goods) |>
    distinct(key) |>
    mutate(retests_cd_goods = TRUE)
  new_families <- est |>
    filter(estimand == "provision", !outcome_family %in% c(cd_goods, "other")) |>
    summarise(new_outcome_families = n_distinct(outcome_family), .by = key)
  new_mechanisms <- mech |>
    filter(type != "preferences") |>
    summarise(other_mechanisms = n_distinct(type), .by = key)
  meta |>
    left_join(study_labels(), by = "key") |>
    left_join(retests, by = "key") |>
    left_join(new_families, by = "key") |>
    left_join(new_mechanisms, by = "key") |>
    left_join(authorship, by = "key") |>
    mutate(
      across(c(retests_cd_goods, overlaps_cd_authors, uses_cd_data), \(x) coalesce(x, FALSE)),
      across(c(new_outcome_families, other_mechanisms), \(x) coalesce(x, 0L)),
      in_cd_states = str_detect(coalesce(setting, ""), cd_states),
      independent_retest = retests_cd_goods & !overlaps_cd_authors & !uses_cd_data
    ) |>
    arrange(year_first) |>
    select(key, label, year_first, setting, retests_cd_goods, in_cd_states, overlaps_cd_authors,
           uses_cd_data, independent_retest, new_outcome_families, other_mechanisms)
}

census_summary <- function(census) {
  census |>
    filter(key != "chattopadhyayDuflo2004") |>
    summarise(
      studies = n(),
      retest_cd_goods = sum(retests_cd_goods),
      independent_retests = sum(independent_retest),
      independent_in_cd_states = sum(independent_retest & in_cd_states),
      add_new_outcomes = sum(new_outcome_families > 0),
      add_new_mechanisms = sum(other_mechanisms > 0)
    )
}

if (sys.nframe() == 0) {
  census <- replication_census()
  write_csv(census, here("review", "output", "replication_census.csv"))
  print(census |> select(label, year_first, retests_cd_goods, in_cd_states, independent_retest, new_outcome_families, other_mechanisms), n = Inf)
  print(census_summary(census))
}
