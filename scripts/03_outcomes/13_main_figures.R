# ------------------------------------------------------------------------------
# Main-text coefficient plots replacing Tables 2, 3, and 4 in ms/ms.tex:
#   - figs/mnrega_raj_05_10_main.pdf       (MNREGA completed projects, 2011-2014)
#   - figs/mnrega_raj_05_10_main_bose.pdf  (MNREGA work demand & women employment)
#   - figs/shrug_raj_05_10_children.pdf    (2019 Mission Antyodaya child outcomes)
#
# Follows visualize-evidence / R/theme.R (know_hidden/ grammar):
#   - theme_paper(), geom_zero(), geom_estimate() (circles only)
#   - Small multiples by election cycle (2005 | 2010) on a shared x-axis
#     (no legend, no arbitrary non-zero reference lines, sentence case)
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(arrow)
  library(cli)
  library(dplyr)
  library(ggplot2)
  library(here)
  library(lmtest)
  library(purrr)
  library(sandwich)
  library(tibble)
})

source(here("R/utils.R"))
source(here("R/mnrega.R"))
source(here("R/theme.R"))

fit_std_coef <- function(df, outcome_map, log_outcomes = character()) {
  ctrl_mask <- df$female_res_2005 == 0 & df$female_res_2010 == 0
  imap_dfr(outcome_map, function(label, col_key) {
    is_log <- col_key %in% log_outcomes
    raw_col <- sub("^log__", "", col_key)
    y_vec <- if (is_log) log(df[[raw_col]] + 1) else df[[raw_col]]
    tmp <- tibble(
      y = y_vec,
      female_res_2005 = df$female_res_2005,
      female_res_2010 = df$female_res_2010
    )
    ctrl_y <- y_vec[ctrl_mask]
    c_mean <- mean(ctrl_y, na.rm = TRUE)
    c_sd <- sd(ctrl_y, na.rm = TRUE)

    fit <- lm(y ~ female_res_2005 + female_res_2010, data = tmp)
    ct <- coeftest(fit, vcov = vcovHC(fit, type = "HC2"))
    n_obs <- stats::nobs(fit)

    tibble(
      outcome_key = col_key,
      outcome_label = label,
      cycle = c("2005 reservation", "2010 reservation"),
      raw_est = as.numeric(ct[c("female_res_2005", "female_res_2010"), "Estimate"]),
      raw_se = as.numeric(ct[c("female_res_2005", "female_res_2010"), "Std. Error"]),
      p_val = as.numeric(ct[c("female_res_2005", "female_res_2010"), "Pr(>|t|)"]),
      ctrl_mean = c_mean,
      ctrl_sd = c_sd,
      n = n_obs
    ) |>
      mutate(
        estimate = .data$raw_est / .data$ctrl_sd,
        se_sd = .data$raw_se / .data$ctrl_sd,
        lower = .data$estimate - 1.96 * .data$se_sd,
        upper = .data$estimate + 1.96 * .data$se_sd
      )
  })
}

make_coef_plot <- function(df, title, subtitle, caption, xlim = c(-0.20, 0.20)) {
  mean_fmt <- ifelse(abs(df$ctrl_mean) >= 100,
                     format(round(df$ctrl_mean, 0), big.mark = ","),
                     sprintf("%.2f", df$ctrl_mean))
  df <- df |>
    mutate(
      y_label = paste0(.data$outcome_label, " (mean ", mean_fmt, ")"),
      cycle = factor(.data$cycle, levels = c("2005 reservation", "2010 reservation"))
    )
  y_levels <- rev(unique(df$y_label))
  df$y_label <- factor(df$y_label, levels = y_levels)

  ggplot(df, aes(x = .data$estimate, y = .data$y_label)) +
    geom_zero() +
    geom_estimate(colour = paper_palette[["ink"]]) +
    facet_wrap(~ cycle, nrow = 1) +
    coord_cartesian(xlim = xlim) +
    labs(
      title = title,
      subtitle = subtitle,
      x = "Effect in control-group standard deviations (95% HC2 CI)",
      y = NULL,
      caption = caption
    ) +
    theme_paper(base_size = 11)
}

main <- function() {
  cli_h1("13_main_figures: generating main-text coefficient plots (Figures 1-3)")

  # 1. MNREGA completed projects (replaces Table 2) ----------------------------
  raj_mnrega <- read_parquet(here("data/raj/mnrega_elex_raj_05_10.parquet")) |>
    add_mnrega_period_totals(list(tot_11_14 = "201[1-4]$"))

  main_map <- c(
    total_comp_project_tot_11_14 = "All projects",
    connectivity_comp_project_tot_11_14 = "Rural roads",
    sanitation_comp_project_tot_11_14 = "Sanitation",
    water_conserve_comp_project_tot_11_14 = "Water conservation",
    water_trad_comp_project_tot_11_14 = "Traditional water"
  )
  df_main <- fit_std_coef(raj_mnrega, main_map)
  p_main <- make_coef_plot(
    df_main,
    title = "Effects of reservations on completed MNREGA projects, 2011-2014",
    subtitle = paste0(
      "Rajasthan GP-level OLS estimates standardized by control-group SD (N = ",
      format(max(df_main$n), big.mark = ","), " GPs)"
    ),
    caption = "Notes: Circles show point estimates; horizontal bars show 95% HC2 CIs. Full regression results in Appendix Table D.1."
  )
  save_figure(p_main, here("figs/mnrega_raj_05_10_main"), width = 7.4, height = 3.8)

  # 2. MNREGA demand for work & women employment (replaces Table 3) ------------
  bd_outcomes <- c(
    "number_of_jobcards_issued",
    "registered_workers_total_workers",
    "registered_workers_women"
  )
  raj_bd <- read_parquet(here("data/raj/mnrega_elex_raj_05_10.parquet")) |>
    add_mnrega_period_totals(
      windows = list(tot_11_14 = "201[1-4]$"),
      column_groups = bd_outcomes
    )

  bd_map <- c(
    number_of_jobcards_issued_tot_11_14 = "Total jobcards",
    registered_workers_total_workers_tot_11_14 = "Registered workers",
    registered_workers_women_tot_11_14 = "Registered women",
    log__number_of_jobcards_issued_tot_11_14 = "Log total jobcards",
    log__registered_workers_total_workers_tot_11_14 = "Log registered workers",
    log__registered_workers_women_tot_11_14 = "Log registered women"
  )
  df_bd <- fit_std_coef(
    raj_bd, bd_map,
    log_outcomes = grep("^log__", names(bd_map), value = TRUE)
  )
  p_bd <- make_coef_plot(
    df_bd,
    title = "Effects of reservations on MNREGA work demand and women's employment",
    subtitle = paste0(
      "Rajasthan GP-level OLS estimates, 2011-2014, standardized by control-group SD (N = ",
      format(max(df_bd$n), big.mark = ","), " GPs)"
    ),
    caption = "Notes: Circles show point estimates; horizontal bars show 95% HC2 CIs. Full regression results in Appendix Table D.2."
  )
  save_figure(p_bd, here("figs/mnrega_raj_05_10_main_bose"), width = 7.4, height = 4.2)

  # 3. Long-term child outcomes (replaces Table 4) -----------------------------
  children_vars <- c(
    total_childs_aged_0_to_3_years_i = "Immunized (0-3 yrs)",
    total_underweight_child_age_unde = "Underweight (<6 yrs)",
    no_of_children_not_attending_sch = "Truant children",
    total_childs_aged_0_to_3_years_r = "Anganwadi enrollment",
    total_minority_children_getting_ = "SC/ST/OBC subsidies"
  )
  elex_shrug <- read_parquet(here("data/raj/shrug_lgd_raj_elex_05_10.parquet"))
  ay <- read_shrug(
    "shrug-antyodaya-csv/antyodaya_shrid.csv.zip",
    col_select = c("shrid2", names(children_vars))
  )
  gp_child <- elex_shrug |>
    inner_join(ay, by = "shrid2", relationship = "one-to-one") |>
    summarise(
      across(all_of(names(children_vars)), sum),
      .by = c("local_body_code", "female_res_2005", "female_res_2010")
    )

  df_child <- fit_std_coef(gp_child, children_vars)
  p_child <- make_coef_plot(
    df_child,
    title = "Effects of reservations on long-term child outcomes, 2019",
    subtitle = "Rajasthan Mission Antyodaya GP-level OLS estimates standardized by control-group SD (N = 4,878 GPs)",
    caption = "Notes: Circles show point estimates; horizontal bars show 95% HC2 CIs. Full regression results in Appendix Table D.3."
  )
  save_figure(p_child, here("figs/shrug_raj_05_10_children"), width = 7.4, height = 3.8)

  cli_alert_success("Wrote figs/mnrega_raj_05_10_main.pdf, figs/mnrega_raj_05_10_main_bose.pdf, and figs/shrug_raj_05_10_children.pdf")
}

if (sys.nframe() == 0L) main()
