# Shared runner for SHRUG Mission Antyodaya (+ optional SECC) GP-level tables.
# Replaces 10 copy-pasted Rajasthan/UP outcome scripts (09a-13b).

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

  ay <- readr::read_csv(
    shrug_path("shrug-antyodaya-csv/antyodaya_shrid.csv.zip"),
    col_select = dplyr::any_of(c("shrid2", names(vars))),
    col_types = readr::cols(.default = readr::col_double(), shrid2 = readr::col_character()),
    show_col_types = FALSE
  )
  joined <- elex_shrug |>
    dplyr::inner_join(ay, by = "shrid2", relationship = "one-to-one")

  if (length(secc_weighted_vars) > 0L) {
    secc <- readr::read_csv(
      shrug_path("shrug-secc-mord-rural-csv/secc_rural_shrid.csv.zip"),
      col_select = dplyr::all_of(c("shrid2", "secc_hh", secc_weighted_vars)),
      col_types = readr::cols(.default = readr::col_double(), shrid2 = readr::col_character()),
      show_col_types = FALSE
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
