# Shared 2001 Census Village Directory balance tests (randomization-inference
# F-test p-values per covariate + multinomial likelihood-ratio omnibus test).

CENSUS_VD_BALANCE_VARS <- list(
  "pc01_vd_t_p"        = "Total population",
  "pc01_vd_t_f"        = "Total population (Female)",
  "pc01_vd_sc_f"       = "Total SC (Female)",
  "pc01_vd_st_f"       = "Total ST (Female)",
  "pc01_vd_medi_fac"   = "Number of medical facilities",
  "pc01_vd_m_home"     = "Number of maternity homes",
  "pc01_vd_mcw_cntr"   = "Number Of Family Welfare Centres",
  "pc01_vd_p_sch"      = "Number of primary schools",
  "pc01_vd_m_sch"      = "Number of middle schools",
  "pc01_vd_handpump"   = "Handpumps",
  "pc01_vd_tap"        = "Tap water",
  "pc01_vd_well"       = "Wells",
  "pc01_vd_bank_fac"   = "Banking facility",
  "pc01_vd_power_supl" = "Power supply",
  "pc01_vd_app_mr"     = "Approach - mud road"
)

# Exact HC2 Wald F-statistic for y ~ factor(g): for one-way group indicators,
# leverage h_i = 1/n_k so HC2 group-mean variance equals s_k^2 / n_k.
hc2_oneway_f <- function(y, g, k) {
  nk <- tabulate(g, nbins = k)
  if (any(nk < 2L)) return(NA_real_)
  s1 <- rowsum(y, g, reorder = FALSE)[, 1]
  s2 <- rowsum(y * y, g, reorder = FALSE)[, 1]
  ord <- unique(g)
  s1 <- s1[match(seq_len(k), ord)]
  s2 <- s2[match(seq_len(k), ord)]
  m <- s1 / nk
  v <- (s2 - nk * m * m) / (nk * (nk - 1))
  if (any(!is.finite(v) | v <= 0)) return(NA_real_)
  w <- 1 / v
  mw <- sum(w * m) / sum(w)
  sum(w * (m - mw)^2) / (k - 1)
}

calculate_ri_p_value <- function(var, df, n_permutations = 1000L) {
  y <- df[[var]]
  g <- as.integer(df$treat)
  ok <- !is.na(y) & !is.na(g)
  y <- y[ok]
  g <- g[ok]
  k <- max(g)
  observed_f_stat <- hc2_oneway_f(y, g, k)

  permuted_f_stats <- numeric(n_permutations)
  for (i in seq_len(n_permutations)) {
    permuted_f_stats[i] <- hc2_oneway_f(y, sample(g), k)
  }

  stopifnot(is.finite(observed_f_stat), all(is.finite(permuted_f_stats)))
  (1 + sum(permuted_f_stats >= observed_f_stat)) / (1 + n_permutations)
}

run_census_balance <- function(shrug_elex_path, out_file, label, footnote_template,
                               balance_vars = CENSUS_VD_BALANCE_VARS,
                               seed = 31415L, n_permutations = 1000L) {
  elex_shrug <- arrow::read_parquet(shrug_elex_path)
  vd_01      <- read_shrug("shrug-vd01-csv/pc01_vd_clean_shrid.csv.zip", col_select = c("shrid2", names(balance_vars)))

  gp_df <- elex_shrug |>
    dplyr::inner_join(vd_01, by = "shrid2", relationship = "one-to-one") |>
    dplyr::mutate(
      treat = factor(
        paste(as.integer(female_res_2005), as.integer(female_res_2010), sep = "-"),
        levels = c("1-1", "1-0", "0-1", "0-0"),
        labels = c("F-F", "F-NF", "NF-F", "NF-NF")
      ),
      cluster_id = local_body_code
    ) |>
    dplyr::group_by(cluster_id, treat) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(names(balance_vars)), \(x) sum(x, na.rm = TRUE)),
      .groups = "drop"
    )

  set.seed(seed)
  f_stats <- purrr::map_dbl(names(balance_vars), \(v) calculate_ri_p_value(v, gp_df, n_permutations))

  balance_long <- gp_df |>
    dplyr::group_by(treat) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(names(balance_vars)), \(x) round(mean(x, na.rm = TRUE), 2)),
      N = dplyr::n(),
      .groups = "drop"
    ) |>
    tidyr::pivot_longer(cols = -treat, names_to = "Variable", values_to = "Value") |>
    tidyr::pivot_wider(names_from = treat, values_from = Value) |>
    dplyr::mutate(
      f_stat   = c(sprintf("%.3f", f_stats), ""),
      Variable = dplyr::recode(Variable, !!!balance_vars)
    )

  # Multinomial likelihood-ratio omnibus test
  set.seed(seed)
  formula    <- as.formula(paste("treat ~", paste(names(balance_vars), collapse = " + ")))
  scaled <- gp_df |>
    dplyr::mutate(dplyr::across(dplyr::all_of(names(balance_vars)), ~ as.numeric(scale(.x))))
  full_model <- nnet::multinom(formula, data = scaled, trace = FALSE, maxit = 1000L)
  null_model <- nnet::multinom(treat ~ 1, data = gp_df, trace = FALSE)
  stopifnot(full_model$convergence == 0, null_model$convergence == 0)
  p_value <- stats::pchisq(
    null_model$deviance - full_model$deviance, full_model$edf - null_model$edf,
    lower.tail = FALSE
  )
  p_label <- if (p_value < 0.001) "$<0.001$" else sprintf("= %.3f", p_value)

  cli::cli_inform(
    "{label}: N = {format(nrow(gp_df), big.mark = ',')} GPs | omnibus multinomial LRT p {p_label}"
  )

  bal_table <- balance_long |>
    dplyr::mutate(
      dplyr::across(where(is.numeric), \(x) ifelse(Variable == "N", formatC(x, format = "f", digits = 0), x))
    ) |>
    kableExtra::kable(
      "latex",
      booktabs  = TRUE,
      col.names = c("Variable", "T-T", "T-C", "C-T", "C-C", "\\textit{p}(F-stat.)"),
      caption   = "Summary statistics and p-value of the F-statistics for variables.",
      label     = label,
      escape    = FALSE,
      align     = c("l", "r", "r", "r", "r", "r")
    ) |>
    kableExtra::kable_styling(latex_options = c("hold_position", "scale_down")) |>
    kableExtra::add_header_above(c(" " = 1L, "Means by Group" = 4L, " " = 1L)) |>
    kableExtra::row_spec(0L, bold = TRUE) |>
    kableExtra::footnote(
      general        = sprintf(footnote_template, p_label),
      escape         = FALSE,
      threeparttable = TRUE
    )

  kableExtra::save_kable(bal_table, file = out_file)
  cli::cli_alert_success("Wrote {.path {out_file}}")
  invisible(list(table = balance_long, lrt_p = p_value))
}
