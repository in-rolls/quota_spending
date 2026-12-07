# Meta-analysis of the literature's estimates.
#
# (a) Provision: effect of women's reservation on goods in each outcome family.
# (b) Preference gaps: women minus men in stated priority for a good.
# (c) Design diagnostics: precision vs sample size, and excess significance.
#
# Outcomes come in incompatible units (counts, shares, logs, indices, logit
# coefficients), and few studies report outcome SDs, so a standardized mean
# difference is rarely computable. The common metric is the partial correlation
# r = t / sqrt(t^2 + df), with SE sqrt((1 - r^2) / df), the standard choice for
# heterogeneous regression estimates in economics meta-analysis (Stanley and
# Doucouliagos 2012). df is the number of independently assigned units (GPs)
# where known; that choice is load-bearing and is reported per estimate.

library(tidyverse)
library(metafor)
library(here)

source(here("review", "scripts", "coding.R"))

out_dir <- here("review", "output")

# Analytic choices live in review/data/analysis_choices.yaml.
analysis_choices <- read_yaml(file.path(data_dir, "analysis_choices.yaml"))
as_choice_table <- function(x) map(x, as_tibble) |> list_rbind()
reverse_coded <- as_choice_table(analysis_choices$reverse_coded)

provision_families <- unlist(analysis_choices$provision_families)

out_of_scope <- as_choice_table(analysis_choices$out_of_scope)

flip_sign <- function(estimates) {
  flips <- estimates |>
    mutate(row_id = row_number()) |>
    inner_join(reverse_coded, by = "key", relationship = "many-to-many") |>
    filter(str_detect(outcome, regex(outcome_pattern, ignore_case = TRUE))) |>
    distinct(row_id) |>
    pull(row_id)
  estimates |>
    mutate(
      reversed = row_number() %in% flips,
      diff = if_else(reversed, -diff, diff)
    )
}

# Prefer the published version of a study when it holds the same estimate.
latest_version <- function(estimates, versions) {
  estimates |>
    left_join(versions |> select(key, version, year), by = c("key", "version")) |>
    group_by(key, outcome_family, estimand) |>
    filter(year == max(year, na.rm = TRUE) | all(is.na(year))) |>
    ungroup()
}

to_partial_r <- function(estimates) {
  estimates |>
    mutate(
      t = diff / se,
      df = coalesce(n_units, n_obs),
      df_source = case_when(!is.na(n_units) ~ "units", !is.na(n_obs) ~ "observations", .default = NA),
      r = t / sqrt(t^2 + df),
      se_r = sqrt((1 - r^2) / df),
      pct_of_control = if_else(!is.na(control_mean) & abs(control_mean) > 0, 100 * diff / abs(control_mean), NA)
    )
}

meta_inputs <- function(codings = read_codings(), estimand_keep = "provision") {
  tidy_estimates(codings) |>
    filter(estimand == estimand_keep) |>
    flip_sign() |>
    latest_version(tidy_versions(codings)) |>
    to_partial_r() |>
    left_join(out_of_scope, by = "key") |>
    mutate(
      usable = !is.na(se) & se > 0 & !is.na(df) & is.na(reason),
      why_excluded = case_when(
        !is.na(reason) ~ reason,
        is.na(se) ~ "no SE (stars only or none)",
        is.na(df) ~ "sample size not reported",
        .default = NA
      )
    )
}

# One estimate per study and family: the preferred specification, else the first.
one_per_study <- function(inputs) {
  inputs |>
    filter(usable) |>
    arrange(desc(coalesce(preferred, FALSE))) |>
    distinct(key, outcome_family, .keep_all = TRUE)
}

pool_family <- function(d) {
  if (nrow(d) < 3) return(NULL)
  fit <- rma(yi = r, sei = se_r, data = d, method = "REML", test = "knha")
  tibble(
    k = fit$k,
    estimate = as.numeric(fit$b),
    ci_lb = fit$ci.lb,
    ci_ub = fit$ci.ub,
    pval = fit$pval,
    tau2 = fit$tau2,
    i2 = fit$I2,
    # Second route: plain inverse-variance (fixed-effect) mean computed by hand.
    ivw_mean = sum(d$r / d$se_r^2) / sum(1 / d$se_r^2)
  )
}

pool_provision <- function(inputs) {
  one_per_study(inputs) |>
    filter(outcome_family %in% provision_families) |>
    nest(.by = outcome_family) |>
    mutate(pooled = map(data, pool_family)) |>
    select(-data) |>
    unnest(pooled)
}

# Excess significance (Ioannidis and Trikalinos 2007): given each family's
# pooled effect as the truth, how many estimates should reach p < .05, against
# how many do?
excess_significance <- function(inputs, pooled) {
  one_per_study(inputs) |>
    inner_join(pooled |> select(outcome_family, true_r = estimate), by = "outcome_family") |>
    mutate(
      power = pnorm(true_r / se_r - qnorm(0.975)) + pnorm(-true_r / se_r - qnorm(0.975)),
      significant = abs(t) > qnorm(0.975)
    ) |>
    summarise(
      k = n(),
      observed_significant = sum(significant),
      expected_significant = sum(power),
      .by = outcome_family
    ) |>
    mutate(
      binom_p = pmap_dbl(list(observed_significant, k, expected_significant), \(o, n, e) {
        binom.test(o, n, p = min(max(e / n, 1e-6), 1 - 1e-6), alternative = "greater")$p.value
      })
    )
}

# Smallest effect, in partial-correlation units, each study could detect with
# 80% power at the 5% level, given its sample size.
minimum_detectable_r <- function(df, power = 0.8, alpha = 0.05) {
  z <- qnorm(1 - alpha / 2) + qnorm(power)
  z / sqrt(df + z^2)
}

pref_gap_inputs <- function(codings = read_codings()) {
  tidy_estimates(codings) |>
    filter(estimand == "pref_gap") |>
    latest_version(tidy_versions(codings)) |>
    left_join(tidy_measurement(codings) |> select(key, pref_method, gap_assumption), by = "key") |>
    mutate(t = diff / se, usable = !is.na(se) & se > 0)
}

if (sys.nframe() == 0) {
  codings <- read_codings()
  inputs <- meta_inputs(codings)
  pooled <- pool_provision(inputs)
  write_csv(inputs, file.path(out_dir, "meta_provision_inputs.csv"))
  write_csv(pooled, file.path(out_dir, "meta_provision_pooled.csv"))
  write_csv(excess_significance(inputs, pooled), file.path(out_dir, "meta_excess_significance.csv"))
  write_csv(pref_gap_inputs(codings), file.path(out_dir, "meta_pref_gap_inputs.csv"))
  print(pooled)
  print(excess_significance(inputs, pooled))
  print(count(inputs, usable, why_excluded))
}

# ---- Claim C1: do women leaders provide more of everything? ----------------
# All provision families together, one estimate per study and family, with a
# study-level random effect because a study contributes several families.
pool_overall <- function(inputs) {
  d <- one_per_study(inputs) |> filter(outcome_family %in% provision_families)
  fit <- rma.mv(yi = r, V = se_r^2, random = ~ 1 | key / outcome_family, data = d, test = "t")
  by_family <- rma.mv(yi = r, V = se_r^2, mods = ~ outcome_family - 1,
                      random = ~ 1 | key / outcome_family, data = d, test = "t")
  list(
    overall = tibble(k = nrow(d), studies = n_distinct(d$key), estimate = as.numeric(fit$b),
                     ci_lb = fit$ci.lb, ci_ub = fit$ci.ub, pval = fit$pval),
    moderator_test = tibble(QM = by_family$QM, QMp = by_family$QMp)
  )
}

# ---- Claim C2: do women leaders do what women want? -------------------------
# Table A2 codes say, for each study, which goods women (F) or men (M) want
# more. If women leaders deliver what women want, provision effects should be
# positive on F goods and negative (or at least smaller) on M goods.
a2_family <- c(drinking_water = "drinking_water", roads = "roads", educ = "schools",
               sanitation = "sanitation", health_child_care = "health", irrigation = "irrigation")

a2_codes <- function(dir = studies_dir) {
  list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE) |>
    map(read_yaml) |>
    map(\(y) map(y$preferences %||% list(), \(p) {
      codes <- p$codes %||% list()
      tibble(key = y$key, a2_row = p$row %||% NA_character_, a2_column = names(codes),
             code = map_chr(codes, \(c) as_chr(c$value)))
    }) |> list_rbind()) |>
    list_rbind() |>
    filter(a2_column %in% names(a2_family), code %in% c("F", "M", "NS")) |>
    mutate(outcome_family = a2_family[a2_column])
}

# A study with several A2 rows (CD by state; Ban & Rao by measure) is matched
# to estimates by state name in the outcome text when it has one; otherwise the
# first row (Ban & Rao's PRA, their tested measure) is used.
alignment_inputs <- function(inputs, codes = a2_codes()) {
  est <- inputs |>
    filter(usable, outcome_family %in% provision_families) |>
    mutate(state = str_extract(outcome, "West Bengal|Rajasthan"))
  first_rows <- codes |> slice_head(n = 1, by = c(key, outcome_family))
  by_state <- est |>
    filter(!is.na(state)) |>
    inner_join(codes, by = c("key", "outcome_family", "state" = "a2_row"))
  by_first <- est |>
    filter(is.na(state) | !key %in% by_state$key) |>
    inner_join(first_rows, by = c("key", "outcome_family"))
  bind_rows(by_state, by_first) |>
    filter(code %in% c("F", "M")) |>
    distinct(key, outcome_family, state, .keep_all = TRUE) |>
    mutate(
      predicted_sign = if_else(code == "F", 1, -1),
      aligned_r = r * predicted_sign,
      aligned = sign(diff) == predicted_sign,
      aligned_significant = aligned & abs(t) > qnorm(0.975),
      against_significant = !aligned & abs(t) > qnorm(0.975)
    )
}

pool_alignment <- function(aligned) {
  fit <- rma.mv(yi = aligned_r, V = se_r^2, random = ~ 1 | key / outcome_family, data = aligned, test = "t")
  tibble(
    k = nrow(aligned), studies = n_distinct(aligned$key),
    share_aligned = mean(aligned$aligned),
    aligned_significant = sum(aligned$aligned_significant),
    against_significant = sum(aligned$against_significant),
    estimate = as.numeric(fit$b), ci_lb = fit$ci.lb, ci_ub = fit$ci.ub, pval = fit$pval
  )
}

consensus_codes <- as_choice_table(analysis_choices$consensus_codes)

consensus_alignment_inputs <- function(inputs) {
  inputs |>
    filter(usable, outcome_family %in% provision_families) |>
    mutate(state = str_extract(outcome, "West Bengal|Rajasthan")) |>
    arrange(desc(coalesce(preferred, FALSE))) |>
    distinct(key, outcome_family, state, .keep_all = TRUE) |>
    inner_join(consensus_codes, by = "outcome_family") |>
    mutate(
      predicted_sign = if_else(code == "F", 1, -1),
      aligned_r = r * predicted_sign,
      aligned = sign(diff) == predicted_sign,
      aligned_significant = aligned & abs(t) > qnorm(0.975),
      against_significant = !aligned & abs(t) > qnorm(0.975)
    )
}

alignment_summary <- function(inputs) {
  own <- alignment_inputs(inputs)
  consensus <- consensus_alignment_inputs(inputs)
  bind_rows(
    pool_alignment(own) |> mutate(test = "Own codes, all studies"),
    pool_alignment(filter(own, key != "chattopadhyayDuflo2004")) |> mutate(test = "Own codes, excluding CD"),
    pool_alignment(consensus) |> mutate(test = "Consensus codes, all studies"),
    pool_alignment(filter(consensus, key != "chattopadhyayDuflo2004")) |> mutate(test = "Consensus codes, excluding CD")
  ) |>
    relocate(test)
}
