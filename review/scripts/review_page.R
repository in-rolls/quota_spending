# One HTML page listing every coded block, for the author's review.
#
# Each study gets its versions, mechanisms, normative claims, measurement
# choices, and estimates, with the quote-check result beside every quote and
# a flag on estimates that did not enter the pooled analysis.

library(tidyverse)
library(htmltools)
library(here)

source(here("review", "scripts", "meta.R"))

checks_path <- here("review", "output", "quote_checks.csv")

check_badge <- function(match) {
  cls <- case_match(match, "full" ~ "ok", "ends" ~ "ok", "partial" ~ "warn", "missing" ~ "bad", .default = "na")
  txt <- case_match(match, "full" ~ "found", "ends" ~ "found (split)", "partial" ~ "partly found",
                    "missing" ~ "not found", .default = "not checked")
  span(class = paste("badge", cls), txt)
}

claim_rows <- function(d, checks, block) {
  if (!"key" %in% names(d) || nrow(d) == 0) return(NULL)
  d |>
    left_join(checks |> filter(block == !!block) |> select(key, quote, match) |> distinct(key, quote, .keep_all = TRUE),
              by = c("key", "quote")) |>
    pmap(\(...) {
      r <- list(...)
      tags$tr(
        tags$td(r$version), tags$td(r$label_col), tags$td(r$status %||% ""),
        tags$td(r$claim %||% ""),
        tags$td(class = "quote", if (!is.na(r$quote)) paste0("“", r$quote, "”") else "", tags$br(),
                tags$span(class = "page", paste("p.", r$page %||% "?")), " ", check_badge(r$match))
      )
    })
}

study_section <- function(key, codings, checks, inputs) {
  x <- codings[[key]]
  label <- study_labels() |> filter(key == !!key) |> pull(label)
  versions <- tidy_versions(codings[key])
  mech <- tidy_mechanisms(codings[key]) |> mutate(label_col = str_replace_all(type, "_", " "))
  norm <- tidy_normative(codings[key]) |> mutate(label_col = str_replace_all(stance, "_", " "), status = NA)
  meas <- tidy_measurement(codings[key])
  est <- tidy_estimates(codings[key])
  if (!"key" %in% names(est)) est <- tibble(key = character(), version = character(), outcome = character())
  est <- est |>
    left_join(inputs |> select(key, version, outcome, usable, why_excluded, r), by = c("key", "version", "outcome"))

  tags$section(
    id = key,
    tags$h2(label),
    tags$p(class = "versions", map(seq_len(nrow(versions)), \(i) tags$span(paste0(versions$version[i], ": ", versions$citation[i], " (", versions$page_offset[i], ")"), tags$br()))),
    tags$h3("Mechanisms"),
    tags$table(tags$thead(tags$tr(map(c("Version", "Type", "Status", "Claim", "Quote"), tags$th))),
               tags$tbody(claim_rows(mech, checks, "mechanism"))),
    tags$h3("Normative claim"),
    tags$table(tags$thead(tags$tr(map(c("Version", "Stance", "", "Claim", "Quote"), tags$th))),
               tags$tbody(claim_rows(norm, checks, "normative"))),
    tags$h3("Measurement"),
    tags$table(tags$tbody(
      tags$tr(tags$th("Preferences"), tags$td(paste(meas$pref_method, "| gap estimated at:", meas$unit_of_gap, "| varies:", meas$gap_assumption, "| tested:", meas$tested_gap))),
      tags$tr(tags$th("Outcomes"), tags$td(paste(meas$outcome_source, "|", meas$outcome_units, "| units:", meas$n_units, meas$assignment_unit)))
    )),
    tags$h3(paste0("Estimates (", nrow(est), ")")),
    tags$table(
      tags$thead(tags$tr(map(c("Version", "Estimand", "Family", "Outcome", "Estimate (SE)", "Where", "Pooled?"), tags$th))),
      tags$tbody(pmap(est, \(...) {
        r <- list(...)
        tags$tr(
          tags$td(r$version), tags$td(r$estimand), tags$td(r$outcome_family), tags$td(r$outcome),
          tags$td(class = "num", sprintf("%s (%s) %s", r$diff, coalesce(as.character(r$se), "—"), coalesce(r$p_or_stars, ""))),
          tags$td(paste(r$table, "p.", r$page)),
          tags$td(if (isTRUE(r$usable)) sprintf("yes, r = %.3f", r$r) else if (r$estimand == "provision") coalesce(r$why_excluded, "not selected") else "—")
        )
      }))
    )
  )
}

page_css <- "
:root { --bg:#fbfbf9; --fg:#1d2430; --muted:#5d6675; --rule:#dfe2e6; --ok:#1d6b3a; --okbg:#e5f4ea; --warn:#9a5a00; --warnbg:#fdf1dc; --bad:#b42318; --badbg:#fdecea; }
@media (prefers-color-scheme: dark) { :root:not([data-theme='light']) { --bg:#14171c; --fg:#e4e7eb; --muted:#9aa3ae; --rule:#2c323a; --ok:#7fd49a; --okbg:#17301f; --warn:#f2b45a; --warnbg:#352816; --bad:#ff8a80; --badbg:#3a1c1a; color-scheme: dark; } }
:root[data-theme='dark'] { --bg:#14171c; --fg:#e4e7eb; --muted:#9aa3ae; --rule:#2c323a; --ok:#7fd49a; --okbg:#17301f; --warn:#f2b45a; --warnbg:#352816; --bad:#ff8a80; --badbg:#3a1c1a; color-scheme: dark; }
body { background: var(--bg); color: var(--fg); font: 14px/1.5 'IBM Plex Sans', system-ui, sans-serif; }
.wrap { max-width: 1200px; margin: 0 auto; padding-block: 28px 60px; padding-left: max(16px, env(safe-area-inset-left, 0px)); padding-right: max(16px, env(safe-area-inset-right, 0px)); }
h1 { font: 650 28px/1.2 'Source Serif 4', Georgia, serif; } h2 { font: 650 21px 'Source Serif 4', Georgia, serif; margin-top: 36px; border-top: 2px solid var(--fg); padding-top: 18px; }
h3 { font-size: 13px; text-transform: uppercase; letter-spacing: .05em; color: var(--muted); margin: 18px 0 6px; }
section { overflow-x: auto; } table { border-collapse: collapse; width: 100%; font-size: 13px; }
th, td { text-align: left; vertical-align: top; padding: 6px 8px; border-bottom: 1px solid var(--rule); }
th { color: var(--muted); font-weight: 600; } td.quote { font-family: 'Source Serif 4', Georgia, serif; min-width: 30ch; } td.num { font-variant-numeric: tabular-nums; white-space: nowrap; }
.page { font-family: 'IBM Plex Mono', monospace; font-size: 12px; color: var(--muted); }
.badge { font-size: 11px; font-weight: 600; padding: 2px 6px; border-radius: 4px; }
.badge.ok { color: var(--ok); background: var(--okbg); } .badge.warn { color: var(--warn); background: var(--warnbg); } .badge.bad, .badge.na { color: var(--bad); background: var(--badbg); }
.versions { font: 12px/1.5 'IBM Plex Mono', monospace; color: var(--muted); }
nav a { margin-right: 10px; white-space: nowrap; color: inherit; }
"

build_review_page <- function(path = here("review", "output", "coding_review.html")) {
  codings <- read_codings()
  checks <- read_csv(checks_path, show_col_types = FALSE)
  inputs <- meta_inputs(codings)
  labels <- study_labels()
  keys <- tidy_meta(codings) |> arrange(year_first) |> pull(key)
  n_found <- sum(checks$match %in% c("full", "ends"))
  page <- tagList(
    tags$title("Coding Review"),
    tags$meta(name = "claude:viewport-fit-sides", content = "cover"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Source+Serif+4:opsz,wght@8..60,650&family=IBM+Plex+Sans:wght@400;600&family=IBM+Plex+Mono&display=swap"),
    tags$style(HTML(page_css)),
    div(class = "wrap",
      tags$h1("Coding review: mechanisms, normative claims, measurement, estimates"),
      tags$p(sprintf("%d studies. %d of %d quotes found in the source text; %d partly found and %d not found are flagged in place. Estimates marked 'yes' entered the pooled analysis.",
                     length(keys), n_found, nrow(checks), sum(checks$match == "partial"), sum(checks$match == "missing"))),
      tags$nav(map(keys, \(k) tags$a(href = paste0("#", k), labels$label[labels$key == k]))),
      map(keys, \(k) study_section(k, codings, checks, inputs))
    )
  )
  write_lines(as.character(page), path)
  path
}

if (sys.nframe() == 0) build_review_page()
