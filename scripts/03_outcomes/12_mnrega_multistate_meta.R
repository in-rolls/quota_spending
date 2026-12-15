# ------------------------------------------------------------------------------
# Multi-state harmonized MNREGA R6 estimates and hierarchical meta-analysis
# across 15 state-election cycles in 7 Indian states:
#   Rajasthan (2010, 2015, 2020), Uttar Pradesh (2010, 2015, 2021),
#   West Bengal (2013, 2018), Tamil Nadu (2011, 2019),
#   Haryana (2010, 2016), Uttarakhand (2014, 2019), and Bihar (2016).
#
# Primary estimand: within-(district x block) difference-in-differences
#   (post-term minus pre-term mean log(1 + annual MNREGA R6 output)), clustered
#   at the district x block level (matching the main-text block FE design).
#   We also report the 3-level REML pooled estimate in post-election levels
#   (plain block FE) alongside DiD to confirm both yield the same null.
#
# Meta-analysis:
#   1. 3-level hierarchical REML (metafor::rma.mv, random = ~ 1 | state / cycle,
#      test = "t") across all 15 state-cycles.
#   2. State-level REML Knapp-Hartung (metafor::rma, k = 7) on each state's
#      block-clustered pooled DiD (accounting for serial correlation across
#      repeated GPs within blocks).
#
# Outputs:
#   tabs/mnrega_multistate_meta.tex
#   tabs/mnrega_multistate_diagnostics.tex
#   figs/mnrega_multistate_meta.pdf
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(here)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(stringi)
  library(stringdist)
  library(fixest)
  library(metafor)
  library(ggplot2)
  library(knitr)
  library(kableExtra)
  library(cli)
})

source(here("R/theme.R"))

LE_MASTER_DIR <- "/Users/soodoku/Documents/GitHub/in-rolls/local_elections/data/master"

norm_name <- function(x) {
  x <- as.character(x)
  x <- stri_trans_general(x, "Any-Latin; Latin-ASCII")
  x <- tolower(trimws(x))
  x <- gsub("^[0-9]+\\s*[-\\.]?\\s*", "", x)
  x <- gsub("\\b(gram\\s+panchayat|grama\\s+panchayat|gp|panchayat)\\b", " ", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  gsub("\\s+", " ", trimws(x))
}

# Strict 1:1 exact + conservative JW matching within (district, block)
match_within_parent <- function(elex_vals, mn_vals, max_dist = 0.14) {
  u_e <- unique(elex_vals[!is.na(elex_vals) & nzchar(elex_vals)])
  u_m <- unique(mn_vals[!is.na(mn_vals) & nzchar(mn_vals)])
  if (length(u_e) == 0L || length(u_m) == 0L) {
    return(tibble(e = character(), m = character(), dist = numeric()))
  }

  exact <- intersect(u_e, u_m)
  out <- tibble(e = exact, m = exact, dist = 0)

  rem_e <- setdiff(u_e, exact)
  rem_m <- setdiff(u_m, exact)
  if (length(rem_e) == 0L || length(rem_m) == 0L) return(out)

  dmat <- stringdistmatrix(rem_e, rem_m, method = "jw", p = 0.1)
  best_j <- max.col(-dmat, ties.method = "first")
  best_d <- dmat[cbind(seq_along(rem_e), best_j)]
  cand <- tibble(e = rem_e, m = rem_m[best_j], dist = best_d) |>
    filter(.data$dist <= max_dist) |>
    arrange(.data$dist) |>
    distinct(.data$m, .keep_all = TRUE)

  bind_rows(out, cand)
}

link_state_mnrega <- function(state_slug, mn_state, cycles, mn_all) {
  el_path <- file.path(LE_MASTER_DIR, paste0("master_", state_slug, ".parquet"))
  el_raw <- read_parquet(el_path) |>
    filter(.data$tier == "gp_head", .data$year %in% as.integer(names(cycles))) |>
    filter(!is.na(.data$reserved_woman))

  el <- el_raw |>
    mutate(
      ed = norm_name(coalesce(.data$district_latin, .data$district)),
      eb = norm_name(coalesce(.data$block_latin, .data$block)),
      eg = norm_name(coalesce(.data$gram_panchayat_latin, .data$gram_panchayat)),
      caste = coalesce(as.character(.data$reserved_caste), "MISSING")
    ) |>
    filter(nzchar(.data$ed), nzchar(.data$eb), nzchar(.data$eg))

  m_st <- mn_all |>
    filter(.data$state == mn_state) |>
    mutate(
      md = norm_name(.data$district),
      mb = norm_name(.data$block),
      mg = norm_name(.data$panchayat)
    )

  m_units <- m_st |> distinct(.data$md, .data$mb, .data$mg, .data$district, .data$block, .data$panchayat)
  d_map <- match_within_parent(el$ed, m_units$md, max_dist = 0.16) |>
    rename(ed = "e", md = "m", d_dist = "dist")

  el_d <- el |> inner_join(d_map, by = "ed")

  b_maps <- lapply(unique(el_d$md), function(d_val) {
    eb_u <- unique(el_d$eb[el_d$md == d_val])
    mb_u <- unique(m_units$mb[m_units$md == d_val])
    match_within_parent(eb_u, mb_u, max_dist = 0.16) |>
      mutate(md = d_val) |>
      rename(eb = "e", mb = "m", b_dist = "dist")
  }) |> bind_rows()

  el_db <- el_d |> inner_join(b_maps, by = c("md", "eb"))

  gp_keys <- el_db |> distinct(.data$md, .data$mb)
  gp_maps <- lapply(seq_len(nrow(gp_keys)), function(i) {
    d_val <- gp_keys$md[i]
    b_val <- gp_keys$mb[i]
    eg_u <- unique(el_db$eg[el_db$md == d_val & el_db$mb == b_val])
    mg_u <- unique(m_units$mg[m_units$md == d_val & m_units$mb == b_val])
    match_within_parent(eg_u, mg_u, max_dist = 0.14) |>
      mutate(md = d_val, mb = b_val) |>
      rename(eg = "e", mg = "m", gp_dist = "dist")
  }) |> bind_rows()

  m_lookup <- m_units |>
    distinct(.data$md, .data$mb, .data$mg, .keep_all = TRUE) |>
    mutate(gp_id = paste(.data$district, .data$block, .data$panchayat, sep = "::"))

  matched <- el_db |>
    inner_join(gp_maps, by = c("md", "mb", "eg")) |>
    inner_join(m_lookup |> select("md", "mb", "mg", "gp_id"), by = c("md", "mb", "mg"))

  term_rows <- list()
  for (yr_chr in names(cycles)) {
    yr <- as.integer(yr_chr)
    post_yrs <- cycles[[yr_chr]]$post
    pre_yrs <- cycles[[yr_chr]]$pre

    agg_win <- function(yrs, prefix = "") {
      m_st |>
        filter(.data$year %in% yrs) |>
        mutate(
          gp_id = paste(.data$district, .data$block, .data$panchayat, sep = "::"),
          water_proj = coalesce(.data$water_conserve_comp_project, 0) +
            coalesce(.data$water_trad_comp_project, 0)
        ) |>
        summarise(
          spend = mean(.data$total_comp_expenditure, na.rm = TRUE),
          works = mean(.data$total_comp_project, na.rm = TRUE),
          roads = mean(.data$connectivity_comp_project, na.rm = TRUE),
          sanit = mean(.data$sanitation_comp_project, na.rm = TRUE),
          water = mean(.data$water_proj, na.rm = TRUE),
          .by = "gp_id"
        ) |>
        mutate(
          log_spend = log1p(pmax(coalesce(.data$spend, 0), 0)),
          log_works = log1p(pmax(coalesce(.data$works, 0), 0)),
          log_roads = log1p(pmax(coalesce(.data$roads, 0), 0)),
          log_sanitation = log1p(pmax(coalesce(.data$sanit, 0), 0)),
          log_water = log1p(pmax(coalesce(.data$water, 0), 0))
        ) |>
        rename_with(~ paste0(prefix, .x), -"gp_id")
    }

    sub_el <- matched |>
      filter(.data$year == yr) |>
      distinct(.data$gp_id, .keep_all = TRUE) |>
      mutate(
        term = yr,
        block_id = paste(.data$md, .data$mb, sep = "::"),
        block_term = paste(.data$md, .data$mb, yr, sep = "::"),
        treat = as.integer(.data$reserved_woman == 1)
      ) |>
      inner_join(agg_win(post_yrs), by = "gp_id") |>
      left_join(agg_win(pre_yrs, prefix = "pre_"), by = "gp_id")

    term_rows[[yr_chr]] <- sub_el
  }

  panel <- bind_rows(term_rows)
  list(
    panel = panel,
    n_elex = nrow(el),
    n_matched = nrow(matched),
    match_rate = nrow(matched) / nrow(el)
  )
}

# Helper for wide Rajasthan and UP parquets
prep_wide_cycle <- function(df, state_name, term_yr, post_yrs, pre_yrs,
                            treat_col, block_expr, caste_col, gp_expr) {
  agg_wide <- function(prefix, yrs) {
    cols <- intersect(paste0(prefix, "_", yrs), names(df))
    if (length(cols) == 0L) return(rep(NA_real_, nrow(df)))
    rowMeans(as.matrix(df[, cols, drop = FALSE]), na.rm = TRUE)
  }
  water_wide <- function(yrs) {
    w1 <- agg_wide("water_conserve_comp_project", yrs)
    w2 <- agg_wide("water_trad_comp_project", yrs)
    ifelse(is.na(w1) & is.na(w2), NA_real_, coalesce(w1, 0) + coalesce(w2, 0))
  }

  caste_val <- if (!is.null(caste_col) && caste_col %in% names(df)) {
    coalesce(as.character(df[[caste_col]]), "MISSING")
  } else {
    rep("ALL", nrow(df))
  }

  tibble(
    state = state_name,
    term = as.integer(term_yr),
    gp_id = as.character(gp_expr),
    block_id = as.character(block_expr),
    caste = caste_val,
    treat = as.integer(df[[treat_col]] == 1),
    log_spend = log1p(pmax(agg_wide("total_comp_expenditure", post_yrs), 0)),
    log_works = log1p(pmax(agg_wide("total_comp_project", post_yrs), 0)),
    log_roads = log1p(pmax(agg_wide("connectivity_comp_project", post_yrs), 0)),
    log_sanitation = log1p(pmax(agg_wide("sanitation_comp_project", post_yrs), 0)),
    log_water = log1p(pmax(water_wide(post_yrs), 0)),
    pre_log_spend = log1p(pmax(agg_wide("total_comp_expenditure", pre_yrs), 0)),
    pre_log_works = log1p(pmax(agg_wide("total_comp_project", pre_yrs), 0)),
    pre_log_roads = log1p(pmax(agg_wide("connectivity_comp_project", pre_yrs), 0)),
    pre_log_sanitation = log1p(pmax(agg_wide("sanitation_comp_project", pre_yrs), 0)),
    pre_log_water = log1p(pmax(water_wide(pre_yrs), 0))
  ) |>
    filter(!is.na(.data$treat), !is.na(.data$block_id), nzchar(.data$block_id),
           is.finite(.data$log_spend)) |>
    mutate(block_term = paste(.data$block_id, .data$term, sep = "::"))
}

prep_wb <- function() {
  read_parquet(here("data/wb/spending_panel.parquet")) |>
    filter(!is.na(.data$woman_reserved), !is.na(.data$spend_total)) |>
    summarise(
      treat = first(as.integer(.data$woman_reserved)),
      block_id = paste(first(.data$district), first(.data$block), sep = "::"),
      caste = coalesce(as.character(first(.data$caste_reservation)), "MISSING"),
      spend = mean(.data$spend_total, na.rm = TRUE),
      works = mean(.data$works, na.rm = TRUE),
      roads = mean(.data$spend_connectivity, na.rm = TRUE),
      sanit = mean(.data$spend_sanitation, na.rm = TRUE),
      water = mean(coalesce(.data$spend_water_conserve, 0) +
                     coalesce(.data$spend_water_trad, 0), na.rm = TRUE),
      .by = c("gp_key", "term")
    ) |>
    mutate(
      state = "West Bengal",
      gp_id = as.character(.data$gp_key),
      block_term = paste(.data$block_id, .data$term, sep = "::"),
      log_spend = log1p(pmax(.data$spend, 0)),
      log_works = log1p(pmax(.data$works, 0)),
      log_roads = log1p(pmax(.data$roads, 0)),
      log_sanitation = log1p(pmax(.data$sanit, 0)),
      log_water = log1p(pmax(.data$water, 0)),
      pre_log_spend = NA_real_,
      pre_log_works = NA_real_,
      pre_log_roads = NA_real_,
      pre_log_sanitation = NA_real_,
      pre_log_water = NA_real_
    )
}

OUTCOMES <- c(
  log_spend = "Log(1 + Spending)",
  log_works = "Log(1 + Works)",
  log_roads = "Log(1 + Roads)",
  log_sanitation = "Log(1 + Sanitation)",
  log_water = "Log(1 + Water)"
)

fit_panel_outcomes <- function(df, state_name, cycle_label, use_did = TRUE) {
  lapply(names(OUTCOMES), function(y) {
    pre_y <- paste0("pre_", y)
    sub <- if (use_did && all(is.finite(df[[pre_y]]) | is.na(df[[pre_y]])) &&
               sum(is.finite(df[[pre_y]])) > 100L) {
      df |>
        mutate(y_val = .data[[y]] - .data[[pre_y]]) |>
        filter(is.finite(.data$y_val))
    } else {
      df |>
        mutate(y_val = .data[[y]]) |>
        filter(is.finite(.data$y_val))
    }
    fit <- feols(y_val ~ treat | block_term, data = sub, vcov = ~block_id)
    tibble(
      state = state_name,
      cycle = cycle_label,
      outcome = y,
      estimate = as.numeric(coef(fit)["treat"]),
      se = as.numeric(se(fit)["treat"]),
      p_value = as.numeric(pvalue(fit)["treat"]),
      n = as.integer(fit$nobs),
      spec = if (use_did && sum(is.finite(df[[pre_y]])) > 100L) "DiD" else "Level"
    )
  }) |> bind_rows()
}

fit_cycle_diagnostics <- function(df, state_name, cycle_label) {
  f_post <- feols(log_spend ~ treat | block_term, data = df, vcov = ~block_id)
  has_pre <- sum(is.finite(df$pre_log_spend)) > 100L
  if (has_pre) {
    sub_pre <- df |> filter(is.finite(.data$pre_log_spend)) |>
      mutate(diff_spend = .data$log_spend - .data$pre_log_spend)
    f_pre <- feols(pre_log_spend ~ treat | block_term, data = sub_pre, vcov = ~block_id)
    f_did <- feols(diff_spend ~ treat | block_term, data = sub_pre, vcov = ~block_id)
    pre_str <- sprintf("%+.3f (%.3f)", coef(f_pre)["treat"], se(f_pre)["treat"])
    pre_p <- sprintf("%.2f", pvalue(f_pre)["treat"])
    did_str <- sprintf("%+.3f (%.3f)", coef(f_did)["treat"], se(f_did)["treat"])
  } else {
    pre_str <- "--"
    pre_p <- "--"
    did_str <- "--"
  }
  tibble(
    State = state_name,
    Cycle = cycle_label,
    N = format(nrow(df), big.mark = ","),
    `Post level (SE)` = sprintf("%+.3f (%.3f)", coef(f_post)["treat"], se(f_post)["treat"]),
    `Pre-term (SE)` = pre_str,
    `Pre p` = pre_p,
    `DiD post - pre (SE)` = did_str
  )
}

main <- function() {
  cli_h1("12_mnrega_multistate_meta: 15-cycle, 7-state harmonized MNREGA R6 & meta-analysis")
  mn_all <- read_parquet(here("data/mnrega/mnrega_r6_multistate.parquet"))

  # 1. Rajasthan (2010, 2015, 2020) -------------------------------------------
  r10_raw <- read_parquet(here("data/raj/mnrega_elex_raj_05_10.parquet"))
  r15_raw <- read_parquet(here("data/raj/mnrega_elex_raj_15_strict.parquet"))
  r20_raw <- read_parquet(here("data/raj/mnrega_elex_raj_20_strict.parquet"))
  raj_panel <- bind_rows(
    prep_wide_cycle(r10_raw, "Rajasthan", 2010L, 2011:2014, 2009:2010,
                    "treat_2010", r10_raw$dist_samiti_2010, "reserved_caste_2010",
                    paste(r10_raw$district, r10_raw$block, r10_raw$panchayat, sep = "::")),
    prep_wide_cycle(r15_raw, "Rajasthan", 2015L, 2016:2019, 2011:2014,
                    "reserved_woman", paste(r15_raw$district_std, r15_raw$samiti_std, sep = "::"),
                    "reserved_caste",
                    paste(r15_raw$district, r15_raw$block, r15_raw$panchayat, sep = "::")),
    prep_wide_cycle(r20_raw, "Rajasthan", 2020L, 2021:2023, 2016:2019,
                    "reserved_woman", paste(r20_raw$district_std, r20_raw$samiti_std, sep = "::"),
                    "reserved_caste",
                    paste(r20_raw$district, r20_raw$block, r20_raw$panchayat, sep = "::"))
  )

  # 2. Uttar Pradesh (2010, 2015, 2021) ---------------------------------------
  u10_raw <- read_parquet(here("data/up/mnrega_elex_up_05_10.parquet"))
  u21_raw <- read_parquet(here("data/up/mnrega_elex_up_05_21.parquet"))
  up_panel <- bind_rows(
    prep_wide_cycle(u10_raw, "Uttar Pradesh", 2010L, 2011:2014, 2009:2010,
                    "women_reserved_2010",
                    paste(u10_raw$district_name_eng_2010, u10_raw$block_code_2010, sep = "::"),
                    "reservation_class_2010",
                    paste(u10_raw$district, u10_raw$block, u10_raw$panchayat, sep = "::")),
    prep_wide_cycle(u21_raw, "Uttar Pradesh", 2015L, 2016:2020, 2011:2015,
                    "women_reserved_2015",
                    paste(u21_raw$district_name_eng_2015, u21_raw$block_name_eng_2015, sep = "::"),
                    "reservation_class_2015",
                    paste(u21_raw$district, u21_raw$block, u21_raw$panchayat, sep = "::")),
    prep_wide_cycle(u21_raw, "Uttar Pradesh", 2021L, 2022:2023, 2016:2020,
                    "women_reserved_2021",
                    paste(u21_raw$district_name_eng_2021, u21_raw$block_name_eng_2021, sep = "::"),
                    "reservation_class_2021",
                    paste(u21_raw$district, u21_raw$block, u21_raw$panchayat, sep = "::"))
  )

  # 3. West Bengal (2013, 2018) -----------------------------------------------
  wb_panel <- prep_wb()

  # 4. New states from local_elections + all-India MNREGA R6 ------------------
  new_specs <- list(
    list(
      state = "Tamil Nadu", slug = "tamil_nadu", mn_state = "TAMIL NADU",
      cycles = list(`2011` = list(post = 2012:2016, pre = 2010:2011),
                    `2019` = list(post = 2020:2023, pre = 2016:2018))
    ),
    list(
      state = "Haryana", slug = "haryana", mn_state = "HARYANA",
      cycles = list(`2010` = list(post = 2011:2015, pre = 2010L),
                    `2016` = list(post = 2017:2021, pre = 2011:2015))
    ),
    list(
      state = "Uttarakhand", slug = "uttarakhand", mn_state = "UTTARAKHAND",
      cycles = list(`2014` = list(post = 2015:2018, pre = 2011:2013),
                    `2019` = list(post = 2020:2023, pre = 2015:2018))
    ),
    list(
      state = "Bihar", slug = "bihar", mn_state = "BIHAR",
      cycles = list(`2016` = list(post = 2017:2020, pre = 2012:2015))
    )
  )

  state_panels <- list(
    `Rajasthan` = raj_panel,
    `Uttar Pradesh` = up_panel,
    `West Bengal` = wb_panel
  )

  for (sp in new_specs) {
    res <- link_state_mnrega(sp$slug, sp$mn_state, sp$cycles, mn_all)
    cli_alert_info("{sp$state}: matched {round(100 * res$match_rate, 1)}% ({nrow(res$panel)} GP-terms)")
    state_panels[[sp$state]] <- res$panel |> mutate(state = sp$state)
  }

  # 5. Estimate cycle-level (15) and state-level (7, block-clustered) models --
  cycle_est_list <- list()
  cycle_lvl_list <- list()
  state_est_list <- list()
  diag_list <- list()

  for (st_name in names(state_panels)) {
    sp_df <- state_panels[[st_name]]
    use_did <- st_name != "West Bengal"

    # State-level pooled estimate (clustered by district x block across cycles)
    state_est_list[[st_name]] <- fit_panel_outcomes(sp_df, st_name, st_name, use_did = use_did)

    # Individual cycle estimates (DiD + post-level benchmark) + diagnostics
    for (cy in sort(unique(sp_df$term))) {
      sub_cy <- sp_df |> filter(.data$term == cy)
      cy_lbl <- paste(st_name, cy)
      cycle_est_list[[cy_lbl]] <- fit_panel_outcomes(sub_cy, st_name, cy_lbl, use_did = use_did)
      cycle_lvl_list[[cy_lbl]] <- fit_panel_outcomes(sub_cy, st_name, cy_lbl, use_did = FALSE)
      diag_list[[cy_lbl]] <- fit_cycle_diagnostics(sub_cy, st_name, as.character(cy))
    }
  }

  cycle_est <- bind_rows(cycle_est_list)
  cycle_lvl <- bind_rows(cycle_lvl_list)
  state_est <- bind_rows(state_est_list)
  diag_tbl <- bind_rows(diag_list)

  # 6. Hierarchical 3-level REML (15 cycles in 7 states) & State-level REML ---
  meta_rows <- lapply(names(OUTCOMES), function(y) {
    sub_c <- cycle_est |> filter(.data$outcome == y, !is.na(.data$estimate), .data$se > 0)
    sub_l <- cycle_lvl |> filter(.data$outcome == y, !is.na(.data$estimate), .data$se > 0)
    sub_s <- state_est |> filter(.data$outcome == y, !is.na(.data$estimate), .data$se > 0)

    # 3-level REML (DiD): random = ~ 1 | state / cycle
    mv <- rma.mv(yi = estimate, V = se^2, random = ~ 1 | state / cycle,
                 data = sub_c, method = "REML", test = "t")
    # 3-level REML (Post level, plain block FE): random = ~ 1 | state / cycle
    mv_l <- rma.mv(yi = estimate, V = se^2, random = ~ 1 | state / cycle,
                   data = sub_l, method = "REML", test = "t")
    # State-level REML + Knapp-Hartung (k = 7 states, and k = 5 non-CD states)
    re_s <- rma(yi = sub_s$estimate, sei = sub_s$se, method = "REML", test = "knha")
    sub_oth <- sub_s |> filter(!(.data$state %in% c("Rajasthan", "West Bengal")))
    re_oth <- rma(yi = sub_oth$estimate, sei = sub_oth$se, method = "REML", test = "knha")
    fe_s <- rma(yi = sub_s$estimate, sei = sub_s$se, method = "FE")

    tibble(
      outcome = y,
      k_cycles = nrow(sub_c),
      k_states = nrow(sub_s),
      n_total = sum(sub_c$n),
      mv_est = as.numeric(mv$b[1]),
      mv_se = as.numeric(mv$se[1]),
      mv_lb = as.numeric(mv$ci.lb[1]),
      mv_ub = as.numeric(mv$ci.ub[1]),
      mv_p = as.numeric(mv$pval[1]),
      tau_state = sqrt(mv$sigma2[1]),
      tau_cycle = sqrt(mv$sigma2[2]),
      lvl_est = as.numeric(mv_l$b[1]),
      lvl_se = as.numeric(mv_l$se[1]),
      lvl_p = as.numeric(mv_l$pval[1]),
      re_est = as.numeric(re_s$b[1]),
      re_se = as.numeric(re_s$se[1]),
      re_lb = as.numeric(re_s$ci.lb[1]),
      re_ub = as.numeric(re_s$ci.ub[1]),
      re_p = as.numeric(re_s$pval[1]),
      oth_est = as.numeric(re_oth$b[1]),
      oth_se = as.numeric(re_oth$se[1]),
      oth_lb = as.numeric(re_oth$ci.lb[1]),
      oth_ub = as.numeric(re_oth$ci.ub[1]),
      oth_p = as.numeric(re_oth$pval[1]),
      tau_s = sqrt(as.numeric(re_s$tau2)),
      i2_s = as.numeric(re_s$I2),
      fe_est = as.numeric(fe_s$b[1]),
      fe_se = as.numeric(fe_s$se[1])
    )
  }) |> bind_rows()

  print(diag_tbl, n = 20)
  print(meta_rows)

  # 7. Export LaTeX tables ----------------------------------------------------
  fmt_cell <- function(b, s, p) {
    stars <- ifelse(is.na(p), "", ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))))
    sprintf("%+.3f%s (%.3f)", b, stars, s)
  }

  cycle_order <- unique(cycle_est$cycle)
  wide_cycles <- cycle_est |>
    mutate(cell = fmt_cell(.data$estimate, .data$se, .data$p_value)) |>
    select("cycle", "outcome", "cell", "n") |>
    group_by(.data$cycle) |>
    mutate(N = format(max(.data$n, na.rm = TRUE), big.mark = ",")) |>
    ungroup() |>
    select(-"n") |>
    pivot_wider(names_from = "outcome", values_from = "cell") |>
    mutate(cycle = factor(.data$cycle, levels = cycle_order)) |>
    arrange(.data$cycle) |>
    mutate(`State & Cycle` = as.character(.data$cycle)) |>
    select("State & Cycle", "N", all_of(names(OUTCOMES)))

  mv_row <- tibble(`State & Cycle` = "Pooled 3-level RE (DiD, 15 cycles)",
                   N = format(max(meta_rows$n_total), big.mark = ","))
  lvl_row <- tibble(`State & Cycle` = "Pooled 3-level RE (Post level, block FE)",
                    N = format(max(meta_rows$n_total), big.mark = ","))
  re_row <- tibble(`State & Cycle` = "Pooled State RE (DiD, 7 states, KH)",
                   N = format(max(meta_rows$n_total), big.mark = ","))
  fe_row <- tibble(`State & Cycle` = "Pooled State FE (inverse-variance)",
                   N = format(max(meta_rows$n_total), big.mark = ","))
  tau_row <- tibble(`State & Cycle` = "DiD Heterogeneity ($\\hat{\\tau}_{\\text{state}}$ / $\\hat{\\tau}_{\\text{cycle}}$)",
                    N = "--")

  for (y in names(OUTCOMES)) {
    r <- meta_rows |> filter(.data$outcome == y)
    mv_row[[y]] <- fmt_cell(r$mv_est, r$mv_se, r$mv_p)
    lvl_row[[y]] <- fmt_cell(r$lvl_est, r$lvl_se, r$lvl_p)
    re_row[[y]] <- fmt_cell(r$re_est, r$re_se, r$re_p)
    fe_row[[y]] <- fmt_cell(r$fe_est, r$fe_se, 2 * pnorm(-abs(r$fe_est / r$fe_se)))
    tau_row[[y]] <- sprintf("%.3f / %.3f", r$tau_state, r$tau_cycle)
  }

  meta_display <- bind_rows(wide_cycles, mv_row, lvl_row, re_row, fe_row, tau_row)
  names(meta_display) <- c("State, Election Cycle", "GP-Terms", unname(OUTCOMES))

  tab_meta <- kable(
    meta_display, format = "latex", booktabs = TRUE, escape = FALSE,
    align = c("l", "r", rep("c", length(OUTCOMES))),
    caption = "Multi-State Harmonized MNREGA DiD Estimates and Hierarchical Meta-Analysis Across 15 State-Election Cycles",
    label = "mnrega_multistate_meta"
  ) |>
    kable_styling(latex_options = c("hold_position", "scale_down"), font_size = 8.5) |>
    row_spec(nrow(wide_cycles), hline_after = TRUE) |>
    row_spec(c(nrow(wide_cycles) + 1L, nrow(wide_cycles) + 2L), bold = TRUE) |>
    footnote(
      general = paste(
        "Each cycle row reports the within-(district x block) difference-in-differences (post-term minus pre-term) coefficient (district x block-clustered SE) for women's seat reservation on log(1 + mean annual MNREGA R6 output).",
        "West Bengal (2013, 2018) uses block FE levels because pre-term FYs are not in its panel (category columns use log spending).",
        "Pooled 3-level RE fits metafor::rma.mv with random intercepts for state and state-cycle (t-distribution CIs) for both DiD and cross-sectional post-election levels (block FE); Pooled State RE pools cycles within each state with district x block clustering before REML Knapp-Hartung meta-analysis across the 7 states.",
        "* p < 0.05, ** p < 0.01, *** p < 0.001."
      ),
      general_title = "Note: ",
      threeparttable = TRUE
    )
  save_kable(tab_meta, here("tabs/mnrega_multistate_meta.tex"))

  tab_diag <- kable(
    diag_tbl, format = "latex", booktabs = TRUE,
    align = c("l", "c", "r", "c", "c", "r", "c"),
    caption = "Pre-Treatment MNREGA Balance vs. Cross-Sectional Levels and DiD Estimates Across All 15 State-Election Cycles",
    label = "mnrega_multistate_diagnostics"
  ) |>
    kable_styling(latex_options = c("hold_position", "scale_down"), font_size = 8.5) |>
    footnote(
      general = paste(
        "All specifications condition on district x block fixed effects with standard errors clustered by district x block, using log(1 + mean annual completed MNREGA expenditure).",
        "Pre-term regresses prior-term log spending on upcoming reservation; DiD regresses (post - pre) log spending on reservation.",
        "Pre-existing level selection explains the cross-sectional anomalies in Bihar 2016 (+0.067 post vs +0.065 pre -> +0.003 DiD), UP 2015 (+0.034 vs +0.040 -> -0.007), Tamil Nadu 2011 (+0.039 vs +0.028 -> +0.011), and Uttarakhand 2014 (-0.051 vs -0.103)."
      ),
      general_title = "Note: ",
      threeparttable = TRUE
    )
  save_kable(tab_diag, here("tabs/mnrega_multistate_diagnostics.tex"))

  # 8. Export theme_paper() 15-cycle forest plot ------------------------------
  plot_cycles <- cycle_est |>
    mutate(
      lower = .data$estimate - 1.96 * .data$se,
      upper = .data$estimate + 1.96 * .data$se,
      kind = "Cycle",
      label = .data$cycle
    ) |>
    select("label", "outcome", "estimate", "lower", "upper", "kind")

  plot_mv <- meta_rows |>
    transmute(
      label = "Pooled 3-level RE (15 cycles)",
      outcome = .data$outcome,
      estimate = .data$mv_est,
      lower = .data$mv_lb,
      upper = .data$mv_ub,
      kind = "Pooled"
    )

  plot_re <- meta_rows |>
    transmute(
      label = "Pooled State RE (7 states)",
      outcome = .data$outcome,
      estimate = .data$re_est,
      lower = .data$re_lb,
      upper = .data$re_ub,
      kind = "Pooled"
    )

  row_levels <- rev(c(cycle_order, "Pooled 3-level RE (15 cycles)", "Pooled State RE (7 states)"))
  plot_df <- bind_rows(plot_cycles, plot_mv, plot_re) |>
    mutate(
      outcome_label = factor(OUTCOMES[.data$outcome], levels = unname(OUTCOMES)),
      label = factor(.data$label, levels = row_levels)
    )

  p_forest <- ggplot(plot_df, aes(x = .data$estimate, y = .data$label, colour = .data$kind)) +
    geom_zero() +
    geom_estimate() +
    facet_wrap(~ outcome_label, ncol = 3, scales = "free_x") +
    scale_colour_manual(values = c(Cycle = paper_palette[["ink"]], Pooled = paper_palette[["accent"]])) +
    labs(
      title = "Women's reservations and MNREGA works across 15 state-election cycles",
      subtitle = "Within-(district x block) DiD estimates and hierarchical REML 95% CIs on log(1 + annual output)",
      x = "Estimated effect of women's reservation (log points)",
      y = NULL,
      caption = paste0(
        "Notes: District x block-clustered 95% CIs per cycle; 3-level REML (state/cycle) and state-level Knapp-Hartung 95% CIs. N = ",
        format(max(meta_rows$n_total), big.mark = ","),
        " GP-terms across 7 states."
      )
    ) +
    theme_paper(base_size = 9.5) +
    theme(legend.position = "none")

  save_figure(p_forest, here("figs/mnrega_multistate_meta"), width = 9.8, height = 6.8)

  # 9. Export compact short-term state-level forest plot (RJ & WB vs 5 other states)
  st_labels <- c(
    "Rajasthan" = "Rajasthan (2010, 15, 20)",
    "West Bengal" = "West Bengal (2013, 18)",
    "Uttar Pradesh" = "Uttar Pradesh (2010, 15, 21)",
    "Tamil Nadu" = "Tamil Nadu (2011, 19)",
    "Haryana" = "Haryana (2010, 16)",
    "Uttarakhand" = "Uttarakhand (2014, 19)",
    "Bihar" = "Bihar (2016)"
  )
  st_plot_states <- state_est |>
    mutate(
      label = st_labels[.data$state],
      lower = .data$estimate - 1.96 * .data$se,
      upper = .data$estimate + 1.96 * .data$se,
      kind = "State"
    ) |>
    select("label", "outcome", "estimate", "lower", "upper", "kind")

  st_plot_oth <- meta_rows |>
    transmute(
      label = "Pooled: 5 other states",
      outcome = .data$outcome,
      estimate = .data$oth_est,
      lower = .data$oth_lb,
      upper = .data$oth_ub,
      kind = "Pooled"
    )

  st_plot_all <- meta_rows |>
    transmute(
      label = "Pooled: all 7 states",
      outcome = .data$outcome,
      estimate = .data$re_est,
      lower = .data$re_lb,
      upper = .data$re_ub,
      kind = "Pooled"
    )

  st_order <- c(
    "Rajasthan (2010, 15, 20)", "West Bengal (2013, 18)",
    "Uttar Pradesh (2010, 15, 21)", "Tamil Nadu (2011, 19)",
    "Haryana (2010, 16)", "Uttarakhand (2014, 19)", "Bihar (2016)",
    "Pooled: 5 other states", "Pooled: all 7 states"
  )
  short_outcomes <- c(
    log_spend = "Log(1 + spending)",
    log_works = "Log(1 + works)",
    log_roads = "Log(1 + roads)",
    log_sanitation = "Log(1 + sanitation)",
    log_water = "Log(1 + water)"
  )
  st_df <- bind_rows(st_plot_states, st_plot_oth, st_plot_all) |>
    mutate(
      outcome_label = factor(short_outcomes[.data$outcome], levels = unname(short_outcomes)),
      label = factor(.data$label, levels = rev(st_order))
    )

  p_short <- ggplot(st_df, aes(x = .data$estimate, y = .data$label, colour = .data$kind)) +
    geom_zero() +
    geom_hline(yintercept = c(2.5, 7.5), colour = "grey85", linewidth = 0.35) +
    geom_estimate() +
    facet_wrap(~ outcome_label, nrow = 1) +
    coord_cartesian(xlim = c(-0.18, 0.18)) +
    scale_colour_manual(values = c(State = paper_palette[["ink"]], Pooled = paper_palette[["accent"]])) +
    labs(
      title = "Short-term effects of women's reservations on MNREGA works across seven states",
      subtitle = "Chattopadhyay & Duflo states (top), five additional states (middle), and REML Knapp-Hartung meta-analyses (bottom)",
      x = "Estimated effect of women's reservation (log points, 95% CI)",
      y = NULL,
      caption = paste0(
        "Notes: Within-(district x block) DiD with district x block-clustered 95% CIs (West Bengal in block-FE levels). ",
        "Pooled rows use REML Knapp-Hartung t-intervals. N = ",
        format(max(meta_rows$n_total), big.mark = ","),
        " GP-terms across 15 cycles."
      )
    ) +
    theme_paper(base_size = 10) +
    theme(legend.position = "none")

  save_figure(p_short, here("figs/mnrega_multistate_short_term"), width = 10.2, height = 4.2)
  cli_alert_success("Wrote tables, figs/mnrega_multistate_meta.pdf, and figs/mnrega_multistate_short_term.pdf")
}

if (sys.nframe() == 0L) main()
