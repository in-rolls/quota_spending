#!/usr/bin/env Rscript
# Stream all-India MNREGA R6 reports (2009-2023) from Dataverse one year at a time,
# verify MD5 against data/mnrega/DATAVERSE.md, extract Bihar, Haryana, Tamil Nadu,
# and Uttarakhand through R/mnrega.R, and delete each raw .csv.gz immediately.
#
# Output: data/mnrega/mnrega_r6_multistate.parquet

suppressPackageStartupMessages({
  library(arrow)
  library(cli)
  library(digest)
  library(dplyr)
  library(here)
  library(janitor)
  library(readr)
  library(stringi)
  library(stringr)
  library(tidyr)
})

source(here("R/utils.R"))
source(here("R/mnrega.R"))

target_states <- c("BIHAR", "HARYANA", "TAMIL NADU", "UTTARAKHAND")

parse_r6_manifest <- function(md_path = here("data/mnrega/DATAVERSE.md")) {
  lines <- readLines(md_path, warn = FALSE)
  r6_lines <- grep("^\\| `data/mnrega/r6/r6-all-\\d{4}\\.csv\\.gz`", lines, value = TRUE)
  rows <- lapply(r6_lines, function(ln) {
    parts <- trimws(strsplit(ln, "\\|")[[1]])
    path <- gsub("`", "", parts[2])
    yr <- as.integer(sub(".*r6-all-(\\d{4})\\.csv\\.gz$", "\\1", path))
    id <- trimws(parts[4])
    md5 <- gsub("`", "", parts[5])
    tibble(year = yr, file_id = id, md5 = md5)
  })
  bind_rows(rows) |> arrange(.data$year)
}

process_one_r6 <- function(gz_path, year) {
  df <- read_csv(gz_path, show_col_types = FALSE, progress = FALSE)
  if (!("state" %in% names(df)) && "State" %in% names(df)) {
    df$state <- df$State
  }
  df <- df |>
    mutate(state = toupper(trimws(as.character(.data$state)))) |>
    filter(.data$state %in% target_states) |>
    clean_names()
  if (nrow(df) == 0L) return(NULL)

  panch_cols <- intersect(c("panchayat", "pancayata", "panchayats", "x2_panchayat"), names(df))
  if (length(panch_cols) > 0L) {
    vals <- lapply(panch_cols, function(col) as.character(df[[col]]))
    df$panchayat <- do.call(coalesce, vals)
    drop_p <- setdiff(panch_cols, "panchayat")
    if (length(drop_p) > 0L) df <- df |> select(-all_of(drop_p))
  }

  df <- df |>
    remove_na_columns() |>
    replace_column_names() |>
    coalesce_columns() |>
    remove_na_columns()

  if ("nan_in_lakhs_completed" %in% names(df)) {
    if ("total_in_lakhs_completed" %in% names(df)) {
      df$total_in_lakhs_completed <- coalesce(df$total_in_lakhs_completed, df$nan_in_lakhs_completed)
    } else {
      df$total_in_lakhs_completed <- df$nan_in_lakhs_completed
    }
  }
  df <- split_r6_cells(df)

  keep_cols <- intersect(
    c(
      "state", "district", "block", "panchayat",
      "total_comp_project", "total_comp_expenditure",
      "total_ongoing_project", "total_ongoing_expenditure",
      "connectivity_comp_project", "connectivity_comp_expenditure",
      "sanitation_comp_project", "sanitation_comp_expenditure",
      "water_conserve_comp_project", "water_conserve_comp_expenditure",
      "water_trad_comp_project", "water_trad_comp_expenditure",
      "drinking_water_comp_project", "drinking_water_comp_expenditure"
    ),
    names(df)
  )

  df |>
    select(all_of(keep_cols)) |>
    mutate(
      year = as.integer(year),
      state = toupper(trimws(as.character(.data$state))),
      district = normalize_string(.data$district),
      block = normalize_string(.data$block),
      panchayat = normalize_string(.data$panchayat)
    )
}

main <- function() {
  cli_h1("10_mnrega_r6_multistate: stream-extract R6 (2009-2023) for 4 new states")
  man <- parse_r6_manifest()
  scratch_dir <- file.path(Sys.getenv("HOME"), "AgentWork/scratch/in-rolls/quota_spending/mnrega_raw/r6")
  dir.create(scratch_dir, recursive = TRUE, showWarnings = FALSE)

  chunks <- list()
  for (i in seq_len(nrow(man))) {
    yr <- man$year[i]
    fid <- man$file_id[i]
    expected_md5 <- man$md5[i]
    gz_path <- file.path(scratch_dir, sprintf("r6-all-%d.csv.gz", yr))
    if (!file.exists(gz_path)) {
      url <- paste0("https://dataverse.harvard.edu/api/access/datafile/", fid)
      status <- system2("curl", c("-fsSL", "-o", gz_path, url))
      if (!identical(status, 0L)) cli_abort("Download failed for R6 {yr} (id {fid})")
    }
    actual_md5 <- digest::digest(file = gz_path, algo = "md5")
    if (!identical(actual_md5, expected_md5)) {
      unlink(gz_path)
      cli_abort("MD5 mismatch for R6 {yr}: got {actual_md5}, expected {expected_md5}")
    }
    res <- process_one_r6(gz_path, yr)
    unlink(gz_path)
    n_res <- if (is.null(res)) 0L else nrow(res)
    if (!is.null(res)) chunks[[length(chunks) + 1L]] <- res
    cli_alert_info("Extracted {yr}: {n_res} rows across 4 states (deleted raw .csv.gz)")
  }

  out <- bind_rows(chunks)
  out_path <- here("data/mnrega/mnrega_r6_multistate.parquet")
  write_parquet(out, out_path)
  cli_alert_success("Wrote {nrow(out)} GP-year rows to {.path data/mnrega/mnrega_r6_multistate.parquet}")
}

if (sys.nframe() == 0L) main()
