# Figures for the literature-review note: forest plots, design diagnostics,
# and the timeline of theory and measurement.

library(tidyverse)
library(here)

source(here("review", "scripts", "meta.R"))

fig_dir <- here("review", "figs")
dir.create(fig_dir, showWarnings = FALSE)

family_labels <- c(
  drinking_water = "Drinking water", roads = "Roads", schools = "Schools",
  sanitation = "Sanitation", health = "Health", irrigation = "Irrigation"
)

theme_note <- function() {
  theme_minimal(base_size = 10) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", hjust = 0),
      plot.title.position = "plot"
    )
}

plot_forest <- function(inputs, pooled, labels) {
  d <- one_per_study(inputs) |>
    filter(outcome_family %in% names(family_labels)) |>
    left_join(labels, by = "key") |>
    mutate(
      family = family_labels[outcome_family],
      study = fct_reorder(label, r),
      lo = r - 1.96 * se_r,
      hi = r + 1.96 * se_r
    )
  p <- pooled |> mutate(family = family_labels[outcome_family])
  ggplot(d, aes(r, study)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_rect(
      data = p, inherit.aes = FALSE,
      aes(xmin = ci_lb, xmax = ci_ub, ymin = -Inf, ymax = Inf),
      fill = "steelblue", alpha = 0.12
    ) +
    geom_vline(data = p, aes(xintercept = estimate), colour = "steelblue") +
    geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.25) +
    facet_wrap(~family, scales = "free_y", ncol = 2) +
    labs(
      x = "Effect of women's reservation (partial correlation)", y = NULL,
      caption = "Points: one estimate per study (95% CI). Blue line and band: random-effects pooled estimate (95% CI)."
    ) +
    theme_note()
}

plot_design <- function(inputs) {
  d <- one_per_study(inputs) |>
    filter(outcome_family %in% names(family_labels)) |>
    mutate(significant = abs(t) > 1.96)
  curve <- tibble(df = exp(seq(log(20), log(12000), length.out = 200))) |>
    mutate(mdr = minimum_detectable_r(df))
  ggplot(d, aes(df, abs(r))) +
    geom_line(data = curve, aes(df, mdr), colour = "grey40", linetype = "dashed") +
    geom_point(aes(shape = significant), size = 2) +
    scale_x_log10(labels = scales::label_comma()) +
    scale_shape_manual(values = c(`FALSE` = 1, `TRUE` = 16), labels = c("p > .05", "p < .05")) +
    labs(
      x = "Independently assigned units (GPs), log scale", y = "|Partial correlation|", shape = NULL,
      caption = "Dashed line: smallest effect detectable with 80% power at the 5% level."
    ) +
    theme_note() +
    theme(legend.position = "top")
}

# Headline mechanism per version: the first mechanism the coder listed for that
# version (the brief asked for the paper's own lead claim first).
headline_mechanisms <- function(codings = read_codings()) {
  versions <- tidy_versions(codings)
  tidy_mechanisms(codings) |>
    mutate(order = row_number()) |>
    slice_min(order, n = 1, by = c(key, version)) |>
    left_join(versions |> select(key, version, year), by = c("key", "version")) |>
    arrange(key, year) |>
    summarise(
      mechanism = if (n_distinct(type) > 1) paste(first(type), last(type), sep = " \u2192 ") else first(type),
      changed = n_distinct(type) > 1,
      .by = key
    )
}

timeline_data <- function(codings = read_codings()) {
  tidy_meta(codings) |>
    left_join(tidy_measurement(codings), by = "key") |>
    left_join(headline_mechanisms(codings), by = "key") |>
    left_join(study_labels(), by = "key") |>
    mutate(
      year = coalesce(year_first, year_published),
      study = fct_reorder(paste0(str_remove(label, " \\(\\d{4}\\)"), " (", year, ")"), -year)
    ) |>
    select(study, year, `Preference measure` = pref_method, `Gap varies by` = gap_assumption,
           `Outcome data` = outcome_source, `Headline mechanism` = mechanism, changed) |>
    pivot_longer(c(`Preference measure`, `Gap varies by`, `Outcome data`, `Headline mechanism`),
                 names_to = "dimension", values_to = "value") |>
    mutate(
      dimension = factor(dimension, levels = c("Preference measure", "Gap varies by", "Outcome data", "Headline mechanism")),
      value = value |> replace_na("\u2014") |> str_replace_all("_", " ") |>
        str_replace("^constant$", "nowhere (constant)") |> str_replace("^not applicable$", "\u2014")
    )
}

plot_timeline <- function(d = timeline_data()) {
  ggplot(d, aes(dimension, study)) +
    geom_tile(aes(fill = value), colour = "white", linewidth = 0.6, show.legend = FALSE) +
    geom_text(aes(label = value, fontface = if_else(dimension == "Headline mechanism" & changed, "bold", "plain")), size = 2.3) +
    scale_x_discrete(position = "top") +
    scale_fill_manual(values = setNames(
      grDevices::hcl.colors(n_distinct(d$value), "Pastel 1"), sort(unique(d$value))
    )) +
    labs(x = NULL, y = NULL,
         caption = "Rows ordered by year of first public version. Bold mechanisms changed between versions (first \u2192 last).") +
    theme_note() +
    theme(panel.grid = element_blank(), axis.text.x = element_text(face = "bold"))
}

method_labels <- c(
  complaints_requests = "Issues raised (complaints)", pra_focus_group = "Village appraisal (PRA)",
  hh_survey_rank = "Survey ranking", wtp_game = "Willingness to contribute",
  allocation_question = "Allocation question", usage_behavior = "Usage"
)

# Gaps are shares (women minus men) but of different things: share of issues
# raised, share ranking a good in the top three, share willing to pay. They are
# plotted side by side, not pooled.
plot_pref_gaps <- function(d = pref_gap_inputs()) {
  d |>
    filter(usable, outcome_family %in% names(family_labels), !str_detect(outcome, "x village Muslim")) |>
    left_join(study_labels(), by = "key") |>
    mutate(
      family = family_labels[outcome_family],
      method = method_labels[pref_method],
      lo = diff - 1.96 * se, hi = diff + 1.96 * se
    ) |>
    ggplot(aes(diff, fct_rev(family), colour = method)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(width = 0.6), size = 0.3) +
    scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
    labs(x = "Women minus men (share points)", y = NULL, colour = "Measure",
         caption = "95% CIs. SEs computed from shares and counts (CD, Deininger et al. 2011) ignore clustering and are too small.") +
    guides(colour = guide_legend(nrow = 2)) +
    theme_note() +
    theme(legend.position = "bottom")
}

# Claim C2: provision effects, signed so that positive means "in the direction
# women's preferences predict" under the literature's consensus coding.
plot_alignment <- function(inputs) {
  consensus_alignment_inputs(inputs) |>
    left_join(study_labels(), by = "key") |>
    mutate(
      study = paste0(label, if_else(is.na(state), "", paste0(", ", state))),
      good = paste0(family_labels[outcome_family], " (", code, ")"),
      lo = aligned_r - 1.96 * se_r, hi = aligned_r + 1.96 * se_r,
      is_cd = key == "chattopadhyayDuflo2004"
    ) |>
    ggplot(aes(aligned_r, fct_reorder(study, aligned_r))) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_pointrange(aes(xmin = lo, xmax = hi, colour = is_cd), size = 0.25) +
    facet_wrap(~good, ncol = 2, scales = "free_y") +
    scale_colour_manual(values = c(`FALSE` = "grey20", `TRUE` = "firebrick"), labels = c("Later studies", "Chattopadhyay & Duflo")) +
    labs(x = "Effect in the direction women's preferences predict (partial correlation)", y = NULL, colour = NULL,
         caption = "F = coded a women's good, M = a men's good. Positive values mean more of F goods or less of M goods under women's reservation.") +
    theme_note() +
    theme(legend.position = "top")
}

if (sys.nframe() == 0) {
  codings <- read_codings()
  inputs <- meta_inputs(codings)
  pooled <- pool_provision(inputs)
  labels <- study_labels()
  ggsave(file.path(fig_dir, "forest_provision.pdf"), plot_forest(inputs, pooled, labels), width = 7.5, height = 8)
  ggsave(file.path(fig_dir, "forest_provision.png"), plot_forest(inputs, pooled, labels), width = 7.5, height = 8, dpi = 150)
  ggsave(file.path(fig_dir, "design_diagnostics.pdf"), plot_design(inputs), width = 6.5, height = 4.5)
  ggsave(file.path(fig_dir, "design_diagnostics.png"), plot_design(inputs), width = 6.5, height = 4.5, dpi = 150)
  ggsave(file.path(fig_dir, "pref_gaps.pdf"), plot_pref_gaps(), width = 7, height = 4.5)
  ggsave(file.path(fig_dir, "pref_gaps.png"), plot_pref_gaps(), width = 7, height = 4.5, dpi = 150)
  ggsave(file.path(fig_dir, "alignment.pdf"), plot_alignment(inputs), width = 8.5, height = 9)
  ggsave(file.path(fig_dir, "alignment.png"), plot_alignment(inputs), width = 8.5, height = 9, dpi = 150)
  ggsave(file.path(fig_dir, "timeline.pdf"), plot_timeline(), width = 10, height = 7)
  ggsave(file.path(fig_dir, "timeline.png"), plot_timeline(), width = 10, height = 7, dpi = 150)
}
