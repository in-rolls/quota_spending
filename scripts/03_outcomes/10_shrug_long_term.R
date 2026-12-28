# Long-term Mission Antyodaya (+ SECC) outcomes for Rajasthan and Uttar Pradesh.
# Replaces scripts 09a-13b with a single declarative table specification.

library(arrow)
library(dplyr)
library(here)
library(purrr)
library(readr)
library(stargazer)

source(here("R/utils.R"))

run_antyodaya_table <- function(state, vars, title, label, notes, out,
                                secc_weighted_vars = character(),
                                float.env = "table", digits = NULL) {
  elex_shrug <- arrow::read_parquet(
    here::here("data", state, paste0("shrug_lgd_", state, "_elex_05_10.parquet"))
  )
  stopifnot(
    !anyNA(elex_shrug$local_body_code),
    !anyDuplicated(elex_shrug$shrid2),
    !anyDuplicated(dplyr::distinct(
      elex_shrug, local_body_code, female_res_2005, female_res_2010
    )$local_body_code)
  )

  ay <- read_shrug(
    "shrug-antyodaya-csv/antyodaya_shrid.csv.zip",
    col_select = c("shrid2", names(vars))
  )
  joined <- elex_shrug |>
    dplyr::inner_join(ay, by = "shrid2", relationship = "one-to-one")

  if (length(secc_weighted_vars) > 0L) {
    secc <- read_shrug(
      "shrug-secc-mord-rural-csv/secc_rural_shrid.csv.zip",
      col_select = c("shrid2", "secc_hh", secc_weighted_vars)
    )
    joined <- joined |>
      dplyr::inner_join(secc, by = "shrid2", relationship = "one-to-one")
    stopifnot(!anyNA(joined$secc_hh), all(joined$secc_hh > 0))
    sum_vars <- setdiff(names(vars), secc_weighted_vars)
    gp <- joined |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(sum_vars), sum),
        dplyr::across(dplyr::all_of(secc_weighted_vars), \(x) stats::weighted.mean(x, w = secc_hh)),
        .by = c(local_body_code, female_res_2005, female_res_2010)
      )
  } else {
    gp <- joined |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(names(vars)), sum),
        .by = c(local_body_code, female_res_2005, female_res_2010)
      )
  }

  models <- purrr::set_names(names(vars), names(vars)) |>
    purrr::map(\(col) lm(stats::reformulate(c("female_res_2005", "female_res_2010"), col), data = gp))

  if (is.null(digits)) {
    custom_stargazer(
      models,
      title = title,
      covariate.labels = c("2005", "2010", "Constant"),
      column.labels = unname(unlist(vars)),
      add.lines = list(c("Covariates", rep("No", length(vars)))),
      label = label,
      notes = paste(cons_term, notes),
      out = here::here(out),
      float.env = float.env
    )
  } else {
    custom_stargazer(
      models,
      digits = digits,
      title = title,
      covariate.labels = c("2005", "2010", "Constant"),
      column.labels = unname(unlist(vars)),
      add.lines = list(c("Covariates", rep("No", length(vars)))),
      label = label,
      notes = paste(cons_term, notes),
      out = here::here(out),
      float.env = float.env
    )
  }
  invisible(models)
}

children_var <- list(
  "total_childs_aged_0_to_3_years_i" = "Immunized",
  "total_underweight_child_age_unde" = "Underweight",
  "no_of_children_not_attending_sch" = "Out of school",
  "total_childs_aged_0_to_3_years_r" = "Anganwadi",
  "total_minority_children_getting_" = "Scholarships"
)

school_var <- list(
  "availability_of_primary_school" = "Primary School",
  "availability_of_middle_school" = "Middle School",
  "total_primary_school_students" = "Tot. Pri. School Students",
  "availability_of_mid_day_meal_sch" = "Mid-day Meal"
)

health_var <- list(
  "phc" = "Primary Health Ctr.",
  "chc" = "Community Health Ctr.",
  "availability_of_mother_child_hea" = "Maternal Health Ctr.",
  "total_anemic_pregnant_women" = "Anemic Preg. Women",
  "total_childs_categorized_non_stu" = "Non-Stunted Children"
)

other_var <- list(
  "total_female_child_age_bw_0_6" = "Female Children",
  "total_hhd_having_bpl_cards" = "BPL Cards",
  "total_no_of_eligible_beneficiari" = "Maternity Benefit",
  "wall_mat_solid_share" = "Solid Wall",
  "roof_mat_solid_share" = "Solid Roof"
)

schemes_var <- list(
  "total_hhd_having_bpl_cards" = "BPL",
  "total_hhd_registered_under_pmjay" = "PMJAY",
  "total_hhd_availing_pension_under" = "NSAP",
  "total_hhd_availing_pmuy_benefits" = "PMUY",
  "total_hhd_having_pmsbhgy_benefit" = "Saubhagya",
  "total_no_of_eligible_beneficiari" = "PMMVY",
  "total_hhd_have_got_pmay_house" = "PMAY",
  "total_hhd_availing_pmjdy_bank_ac" = "PMJD"
)

housing_vars <- c("wall_mat_solid_share", "roof_mat_solid_share")

for (state in c("raj", "up")) {
  suffix <- if (state == "up") " (UP)" else ""

  run_antyodaya_table(
    state = state, vars = children_var,
    title = paste0("Effects of Reservations on Long-term Outcomes Concerning Children", suffix),
    label = paste0(state, "_shrug_children_05_10"),
    notes = "The outcomes are from the Mission Antyodaya Survey from 2020.
                   The village level outcomes have been aggregated to a GP level. The outcomes are:
                    (i) Immunized: The number of 0--3 year old children who are immunized;
                    (ii) Underweight: The number of underweight children under 6;
                    (iii) Out of school: The number of children not attending school;
                    (iv) Anganwadi: The number of children aged 0--3 registered in Anganwadis;
                    (v) Scholarships: The number of SC/ST/OBC/minority children receiving scholarships.",
    out = paste0("tabs/shrug_", state, "_05_10_children.tex")
  )

  run_antyodaya_table(
    state = state, vars = school_var,
    title = paste0("Effects of Reservations on Long-term Outcomes Concerning Schooling", suffix),
    label = paste0(state, "_shrug_schooling_05_10"),
    notes = "The outcomes are from the Mission Antyodaya Facilities Survey from 2020.
                     The village level outcomes have been aggregated (summed) to the GP level.
                     The outcomes are:
                         (i) Primary School: Number of villages in the GP with a primary school;
                         (ii) Middle School: Number of villages in the GP with a middle school;
                         (iii) Tot. Pri. School Students: Total number of students enrolled in primary schools in the GP;
                         (iv) Mid-day Meal: Number of villages in the GP with a mid-day meal facility for students in school.",
    out = paste0("tabs/shrug_", state, "_05_10_schooling.tex")
  )

  run_antyodaya_table(
    state = state, vars = health_var,
    title = if (state == "raj") {
      "Effects of Reservations on Long-term Outcomes Concerning Health"
    } else {
      "Effects of Reservations on Long-term Health Related Outcomes (UP)"
    },
    label = paste0(state, "_shrug_health_05_10"),
    notes = "The outcomes are from the Mission Antyodaya Facilities Survey from 2020. The village level outcomes have been aggregated (summed) to the GP level. The outcomes are:
                    (i) Primary Health Ctr.: Number of villages in the GP with a primary health center;
                    (ii) Community Health Ctr.: Number of villages in the GP with a community health center;
                    (iii) Maternal Health Ctr.: Number of villages in the GP with a maternal health facility;
                    (iv) Anemic Preg. Women: The number of anemic pregnant women;
                    (v) Non-Stunted Children: The number of children categorized as non-stunted as per ICDS.",
    out = paste0("tabs/shrug_", state, "_05_10_health.tex"),
    float.env = "sidewaystable"
  )

  run_antyodaya_table(
    state = state, vars = other_var,
    secc_weighted_vars = housing_vars,
    digits = 3,
    title = paste0("Effects of Reservations on Other Short- and Long-term Outcomes", suffix),
    label = paste0(state, "_shrug_other_05_10"),
    notes = "The first three outcomes are from the Mission Antyodaya Survey from
    2020; housing shares are from SECC (2012). Counts are summed to GP
    level; shares use SECC household counts as weights. A GP housing
    share is missing if any linked village share is missing. The outcomes
    are: (i) Female Children: The number of female children (0-6 years);
    (ii) BPL Cards: The number of households with a BPL ration card;
    (iii) Maternity Benefit: The number of eligible beneficiaries under
    Pradhan Mantri Matru Vandana Yojana (PMMVY); (iv) Solid Wall: Share
    of households with solid wall - wood/stone/sheets/burnt
    brick/concrete; (v) Solid Roof: Share of households with solid roof -
    stone/slate sheets/concrete burned brick.",
    out = paste0("tabs/shrug_", state, "_05_10_other.tex")
  )

  run_antyodaya_table(
    state = state, vars = schemes_var,
    title = paste0("Effects of Reservations on Long-term Outcomes Concerning 8 Key Gov. Schemes", suffix),
    label = paste0(state, "_shrug_schemes_05_10"),
    notes = "The outcomes are from the Mission Antyodaya Survey from 2020.
                   The village level outcomes have been aggregated to a GP level. The outcomes are:
                   (i) BPL: The number of households with BPL Cards;
                   (ii) PMJAY: The number of households registered under PM Jan Arogya Yojana;
                   (iii) NSAP: The number of households with pensions under National Social Assistance Programme;
                   (iv) PMUY: The number of households with LPG connection under PM Ujjwala Yojana;
                   (v) Saubhagya: The number of households with electricity connection under Saubhagya;
                   (vi) PMMVY: The number of beneficiaries under PM Matru Vandana Yojana;
                   (vii) PMAY: HH receiving subsidies under PM Awaas Yojana;
                   (viii) PMJD: HH with zero-balance bank account under PM Jan Dhan",
    out = paste0("tabs/shrug_", state, "_05_10_schemes.tex")
  )
}
