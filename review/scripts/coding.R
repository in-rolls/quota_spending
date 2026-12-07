# Read lit/coding/<key>.yaml files into tidy tibbles.
#
# One coding file per study holds versions, mechanism claims, normative claims,
# measurement choices and estimates (schema: lit/coding/BRIEF.md). These
# functions flatten each block into a long tibble keyed by study and version.

library(tidyverse)
library(yaml)
library(here)

coding_dir <- here("lit", "coding")
studies_dir <- here("lit", "studies")

# Coders could only use the brief's fixed vocabulary. Two mechanisms recurred
# that it lacked (role models; income and bargaining power), so coders put them
# under "other". Re-label those from the claim text.
recode_mechanism_type <- function(type, claim) {
  case_when(
    type == "other" & str_detect(claim, regex("role.?model", ignore_case = TRUE)) ~ "role_model",
    type == "other" & str_detect(claim, regex("income|bargain|empower", ignore_case = TRUE)) ~ "income_bargaining",
    .default = type
  )
}

null_to_na <- function(x) if (is.null(x)) NA else x

as_chr <- function(x) if (is.null(x) || length(x) == 0) NA_character_ else as.character(x)

read_coding_file <- function(path) {
  read_yaml(path)
}

read_codings <- function(dir = coding_dir) {
  files <- list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE)
  set_names(map(files, read_coding_file), path_ext_remove_base(files))
}

path_ext_remove_base <- function(paths) tools::file_path_sans_ext(basename(paths))

study_labels <- function(dir = studies_dir) {
  files <- list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE)
  map(files, \(f) {
    y <- read_yaml(f)
    tibble(key = y$key, label = y$label)
  }) |>
    list_rbind()
}

tidy_versions <- function(codings) {
  imap(codings, \(x, key) {
    map(x$versions %||% list(), \(v) tibble(
      key = key,
      version = as_chr(v$id),
      file = as_chr(v$file),
      citation = as_chr(v$citation),
      year = as.integer(null_to_na(v$year)),
      page_offset = as_chr(v$page_offset)
    )) |>
      list_rbind()
  }) |>
    list_rbind()
}

tidy_meta <- function(codings) {
  imap(codings, \(x, key) tibble(
    key = key,
    year_first = as.integer(null_to_na(x$meta$year_first)),
    year_published = as.integer(null_to_na(x$meta$year_published)),
    setting = as_chr(x$meta$setting),
    design = as_chr(x$meta$design)
  )) |>
    list_rbind()
}

tidy_claims <- function(codings, block) {
  imap(codings, \(x, key) {
    map(x[[block]] %||% list(), \(m) tibble(
      key = key,
      version = as_chr(m$version),
      claim = as_chr(m$claim),
      type = as_chr(m$type),
      stance = as_chr(m$stance),
      status = as_chr(m$status),
      direction = as_chr(m$direction),
      quote = as_chr(m$quote),
      page = as_chr(m$page),
      note = as_chr(m$note)
    )) |>
      list_rbind()
  }) |>
    list_rbind()
}

data_dir <- here("review", "data")

# Read a YAML list of records into a tibble, one row per record.
read_yaml_table <- function(path) {
  read_yaml(path) |>
    map(\(r) as_tibble(map(r, \(v) v %||% NA))) |>
    list_rbind()
}

# Mechanisms the coders left as "other", typed by hand (review/data).
other_recodes <- read_yaml_table(file.path(data_dir, "mechanism_recodes.yaml"))

apply_other_recodes <- function(mechanisms) {
  hits <- other_recodes |>
    cross_join(mechanisms |> mutate(row_id = row_number()) |> select(row_id, key_m = key, claim)) |>
    filter(key == key_m, str_starts(claim, fixed(claim_start))) |>
    select(row_id, new_type)
  mechanisms |>
    mutate(row_id = row_number()) |>
    left_join(hits, by = "row_id") |>
    mutate(type = if_else(type == "other" & !is.na(new_type), new_type, type)) |>
    select(-row_id, -new_type)
}

tidy_mechanisms <- function(codings) {
  tidy_claims(codings, "mechanism") |>
    select(-stance) |>
    mutate(type = recode_mechanism_type(type, coalesce(claim, ""))) |>
    apply_other_recodes()
}

tidy_normative <- function(codings) {
  tidy_claims(codings, "normative") |>
    select(key, version, claim, stance, quote, page, note)
}

tidy_measurement <- function(codings) {
  imap(codings, \(x, key) {
    p <- x$measurement$preferences %||% list()
    o <- x$measurement$outcomes %||% list()
    tibble(
      key = key,
      pref_method = as_chr(p$method),
      unit_of_gap = as_chr(p$unit_of_gap),
      gap_assumption = as_chr(p$gap_assumption),
      tested_gap = as_chr(p$tested_gap),
      pref_quote = as_chr(p$quote),
      pref_page = as_chr(p$page),
      outcome_source = as_chr(o$source),
      outcome_units = as_chr(o$units),
      n_units = suppressWarnings(as.numeric(null_to_na(o$n_units))),
      assignment_unit = as_chr(o$assignment_unit),
      outcome_quote = as_chr(o$quote),
      outcome_page = as_chr(o$page)
    )
  }) |>
    list_rbind()
}

num <- function(x) suppressWarnings(as.numeric(null_to_na(x)))

tidy_estimates <- function(codings) {
  imap(codings, \(x, key) {
    map(x$estimates %||% list(), \(e) tibble(
      key = key,
      version = as_chr(e$version),
      estimand = as_chr(e$estimand),
      outcome = as_chr(e$outcome),
      outcome_family = as_chr(e$outcome_family),
      diff = num(e$diff),
      se = num(e$se),
      se_source = as_chr(e$se_source),
      p_or_stars = as_chr(e$p_or_stars),
      control_mean = num(e$control_mean),
      control_sd = num(e$control_sd),
      n_units = num(e$n_units),
      n_obs = num(e$n_obs),
      adjusted = as.logical(null_to_na(e$adjusted)),
      table = as_chr(e$table),
      page = as_chr(e$page),
      preferred = as.logical(null_to_na(e$preferred)),
      note = as_chr(e$note)
    )) |>
      list_rbind()
  }) |>
    list_rbind()
}

# All quotes in one table, for verification against the PDFs.
tidy_quotes <- function(codings) {
  bind_rows(
    tidy_mechanisms(codings) |> transmute(key, version, block = "mechanism", quote, page),
    tidy_normative(codings) |> transmute(key, version, block = "normative", quote, page),
    tidy_measurement(codings) |>
      transmute(key, version = NA_character_, block = "preferences", quote = pref_quote, page = pref_page),
    tidy_measurement(codings) |>
      transmute(key, version = NA_character_, block = "outcomes", quote = outcome_quote, page = outcome_page)
  ) |>
    filter(!is.na(quote), str_length(quote) > 0)
}
