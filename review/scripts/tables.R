# LaTeX tables for the literature-review note, written to review/tabs/.

library(tidyverse)
library(kableExtra)
library(glue)
library(here)

source(here("review", "scripts", "meta.R"))
source(here("review", "scripts", "figures.R"))

tab_dir <- here("review", "tabs")
dir.create(tab_dir, showWarnings = FALSE)

pretty_type <- function(x) x |> str_replace_all("_", " ") |> str_replace_all("\u2192", "to")

# Render a data frame as a booktabs longtable with kableExtra. `widths` are
# column widths in cm; text columns wrap within them.
write_table <- function(df, name, caption, label, widths, note = NULL) {
  tab <- df |>
    mutate(across(everything(), \(x) coalesce(as.character(x), ""))) |>
    kbl(format = "latex", booktabs = TRUE, longtable = TRUE, caption = caption,
        label = str_remove(label, "^tab:"), linesep = "") |>
    kable_styling(latex_options = "repeat_header", font_size = 8, repeat_header_text = "(continued)")
  for (i in seq_along(widths)) tab <- column_spec(tab, i, width = paste0(widths[i], "cm"))
  if (!is.null(note)) tab <- footnote(tab, general = note, general_title = "Note:", threeparttable = TRUE)
  save_kable(tab, file.path(tab_dir, name))
}

mechanism_table <- function(codings = read_codings()) {
  labels <- study_labels()
  versions <- tidy_versions(codings)
  tidy_mechanisms(codings) |>
    left_join(versions |> select(key, version, citation, year), by = c("key", "version")) |>
    left_join(labels, by = "key") |>
    arrange(year, label, version) |>
    transmute(
      Study = label,
      Version = coalesce(citation, version),
      Mechanism = pretty_type(type),
      Status = status,
      Claim = claim,
      Page = page
    )
}

normative_table <- function(codings = read_codings()) {
  labels <- study_labels()
  versions <- tidy_versions(codings)
  tidy_normative(codings) |>
    left_join(versions |> select(key, version, citation, year), by = c("key", "version")) |>
    left_join(labels, by = "key") |>
    arrange(year, label) |>
    transmute(
      Study = label,
      Version = coalesce(citation, version),
      Stance = pretty_type(stance),
      Claim = coalesce(claim, "No claim about quota policy."),
      Quote = if_else(is.na(quote), "", paste0("``", quote, "'' (p. ", page, ")"))
    )
}

mechanism_summary_table <- function(codings = read_codings()) {
  counts <- tidy_mechanisms(codings) |>
    count(key, status) |>
    pivot_wider(names_from = status, values_from = n, values_fill = 0)
  headline_mechanisms(codings) |>
    left_join(counts, by = "key") |>
    left_join(study_labels(), by = "key") |>
    left_join(tidy_meta(codings) |> select(key, year_first), by = "key") |>
    arrange(year_first, label) |>
    transmute(
      Study = label,
      `Headline mechanism (first to last version)` = pretty_type(mechanism),
      Tested = tested, Asserted = asserted, Speculated = speculated
    )
}

normative_summary_table <- function(codings = read_codings()) {
  versions <- tidy_versions(codings)
  # Coders wrote "Same claim as in <version>" for repeated claims; carry the
  # earlier version's wording forward.
  tidy_normative(codings) |>
    left_join(versions |> select(key, version, year), by = c("key", "version")) |>
    arrange(key, year) |>
    group_by(key) |>
    mutate(claim = if_else(str_detect(coalesce(claim, ""), "^Same"), first(claim), claim)) |>
    filter(year == max(year, na.rm = TRUE) | all(is.na(year))) |>
    slice_head(n = 1) |>
    ungroup() |>
    left_join(study_labels(), by = "key") |>
    left_join(tidy_meta(codings) |> select(key, year_first), by = "key") |>
    arrange(year_first, label) |>
    transmute(Study = label, `Stance (latest version)` = pretty_type(stance), Claim = coalesce(claim, "No claim about quota policy."))
}

fmt_ci <- function(est, lo, hi) sprintf("%.3f [%.3f, %.3f]", est, lo, hi)

claims_table <- function(inputs) {
  overall <- pool_overall(inputs)
  align <- alignment_summary(inputs)
  own_ex <- align |> filter(test == "Own codes, excluding CD")
  con_ex <- align |> filter(test == "Consensus codes, excluding CD")
  values <- list(
    c1_k = overall$overall$k, c1_studies = overall$overall$studies,
    c1_ci = fmt_ci(overall$overall$estimate, overall$overall$ci_lb, overall$overall$ci_ub),
    c1_mod_p = sprintf("%.2f", overall$moderator_test$QMp),
    c2_share = sprintf("%.0f%%", 100 * con_ex$share_aligned),
    c2_sig_for = con_ex$aligned_significant, c2_sig_against = con_ex$against_significant,
    c2_ci = fmt_ci(con_ex$estimate, con_ex$ci_lb, con_ex$ci_ub),
    c2_own_k = own_ex$k, c2_own_ci = fmt_ci(own_ex$estimate, own_ex$ci_lb, own_ex$ci_ub)
  )
  read_yaml_table(file.path(data_dir, "claims.yaml")) |>
    mutate(evidence = map_chr(evidence, \(e) glue_data(values, e))) |>
    transmute(Claim = paste0(id, ". ", claim), `What it predicts` = predicts, Evidence = evidence, Verdict = verdict)
}

alignment_table <- function(inputs) {
  alignment_summary(inputs) |>
    transmute(
      Test = test, Estimates = k, Studies = studies,
      `Share with predicted sign` = sprintf("%.0f%%", 100 * share_aligned),
      `Significant: predicted / against` = sprintf("%d / %d", aligned_significant, against_significant),
      `Pooled aligned r` = fmt_ci(estimate, ci_lb, ci_ub)
    )
}

inference_moves_table <- function() {
  read_yaml_table(file.path(data_dir, "inference_moves.yaml")) |>
    transmute(Move = move, `Assumption it needs` = assumes, `Used by` = used_by, `Why it is fragile` = fragile)
}

census_table <- function(census) {
  census |>
    filter(key != "chattopadhyayDuflo2004") |>
    transmute(
      Study = label, Year = year_first,
      `Re-tests water or roads` = if_else(retests_cd_goods, "yes", ""),
      `Independent of CD` = if_else(independent_retest, "yes", ""),
      `In CD's states` = if_else(in_cd_states, "yes", ""),
      `New outcome families` = new_outcome_families,
      `Mechanism types beyond preferences` = other_mechanisms
    )
}

pooled_table <- function(pooled, excess) {
  pooled |>
    left_join(excess |> select(outcome_family, observed_significant, expected_significant, binom_p), by = "outcome_family") |>
    transmute(
      Outcome = str_to_sentence(str_replace_all(outcome_family, "_", " ")),
      Studies = k,
      `Pooled r` = sprintf("%.3f", estimate),
      `95% CI` = sprintf("[%.3f, %.3f]", ci_lb, ci_ub),
      `I2 (%)` = sprintf("%.0f", i2),
      `Fixed-effect mean` = sprintf("%.3f", ivw_mean),
      `Significant: observed / expected` = sprintf("%d / %.1f", observed_significant, expected_significant),
      `Excess p` = sprintf("%.2f", binom_p)
    )
}

if (sys.nframe() == 0) {
  codings <- read_codings()
  inputs <- meta_inputs(codings)
  pooled <- pool_provision(inputs)
  excess <- excess_significance(inputs, pooled)
  source(here("review", "scripts", "replication_census.R"))

  write_table(claims_table(inputs), "claims.tex",
              "The claims, what they predict, and what the evidence shows", "tab:claims", c(3, 3, 6.2, 1.8))
  write_table(alignment_table(inputs), "alignment.tex",
              "Do provision effects follow women's preferences?", "tab:alignment", c(3.6, 1.3, 1.2, 1.8, 2.2, 3.2),
              "Aligned r: each estimate signed so that positive means in the direction women's preferences predict; pooled with study random effects. Consensus codes: water, sanitation and health are women's goods; roads and irrigation men's.")
  write_table(inference_moves_table(), "moves.tex",
              "How the literature learns: inferential moves and what they assume", "tab:moves", c(3, 3.2, 3.6, 4.2))
  write_table(census_table(replication_census(codings)), "census.tex",
              "Which later studies re-test Chattopadhyay and Duflo's core estimand", "tab:census", c(3.4, 0.8, 1.6, 1.6, 1.4, 1.6, 2),
              "Re-tests: reports an effect of women's reservation on drinking water or roads provision. Independent: no author overlap with CD and not CD's data.")
  write_table(pooled_table(pooled, excess), "pooled.tex",
              "Pooled effects of women's reservation on provision", "tab:pooled", c(1.8, 1, 1.2, 2.2, 1, 1.6, 2.2, 1.1),
              "Partial correlations, random-effects (REML, Knapp-Hartung). One estimate per study and outcome family. Expected significant counts assume the pooled effect is the true effect in every study (Ioannidis and Trikalinos 2007).")
  write_table(mechanism_summary_table(codings), "mechanism_summary.tex",
              "Headline mechanism and how claims are supported, by study", "tab:mechanism-summary", c(3.6, 5.6, 1.1, 1.3, 1.5),
              "Headline mechanism: the first mechanism the paper offers in its earliest and latest versions we hold. Counts are of all mechanism claims coded across versions (Appendix).")
  write_table(normative_summary_table(codings), "normative_summary.tex",
              "What each study says about quota policy (latest version)", "tab:normative-summary", c(3.6, 2.1, 8.6))
  write_table(mechanism_table(codings), "mechanisms.tex",
              "Mechanisms offered, by study and version", "tab:mechanisms", c(2.2, 2.4, 1.9, 1.3, 5.6, 1),
              "Status: tested = the paper estimates something bearing on the mechanism; asserted = stated as the explanation without a test; speculated = offered as one possibility.")
  write_table(normative_table(codings), "normative.tex",
              "Normative claims about quotas, by study and version", "tab:normative", c(2.2, 2.4, 1.5, 4.2, 4.4))
}
