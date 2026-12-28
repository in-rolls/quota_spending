# Run from the project root using the committed panels only.
read_panel <- function(state, file) {
  as.data.frame(arrow::read_parquet(file.path("data", state, paste0(file, ".parquet"))))
}

for (state in c("raj", "up")) {
  stem <- paste0("shrug_lgd_", state, "_elex_05_10")
  links <- read_panel(state, "lgd_election_links")
  panel <- read_panel(state, stem)
  strict <- read_panel(state, paste0(stem, "_strict"))
  accepted <- subset(links, match_status %in% c("exact", "exact_other_block", "fuzzy", "reviewed"))
  ids <- c("election_id", "local_body_code", "match_status")
  stopifnot(
    !anyDuplicated(accepted$election_id), !anyDuplicated(accepted$local_body_code),
    !anyDuplicated(panel$shrid2), !anyNA(panel$shrid2),
    nrow(unique(panel[ids])) == nrow(accepted),
    nrow(merge(unique(panel[ids]), accepted, by = ids)) == nrow(accepted),
    length(unique(panel$election_id)) == nrow(accepted),
    setequal(strict$shrid2, panel$shrid2[panel$match_status == "exact"]),
    !anyDuplicated(strict$shrid2)
  )
  actual <- c(nrow(links), nrow(accepted), nrow(panel),
              sum(accepted$match_status == "exact"), sum(accepted$match_status == "fuzzy"))
  expected <- if (state == "raj") c(8117, 5789, 20816, 2689, 2325) else c(41890, 32465, 53322, 11823, 20640)
  stopifnot(all(actual == expected))

  works <- read_panel(state, paste0("mnrega_elex_", state, "_05_10"))
  complete <- complete.cases(works[paste0("total_comp_project_", 2011:2014)])
  expected <- if (state == "raj") c(4353, 4315) else c(24017, 23700)
  stopifnot(all(c(nrow(works), sum(complete)) == expected))
}

# Each script starts with no output directory. Compare its tables to the
# committed copies and check the full-precision results behind the text.
run <- function(script, tables) {
  tmp <- tempfile("replication-")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  dir.create(file.path(tmp, "tabs"))
  stopifnot(file.copy("quota_spending.Rproj", tmp))
  for (dir in c("R", "data", "scripts")) {
    stopifnot(file.symlink(normalizePath(dir), file.path(tmp, dir)))
  }
  root <- getwd()
  setwd(tmp)
  on.exit(setwd(root), add = TRUE, after = FALSE)
  status <- system2(file.path(R.home("bin"), "Rscript"), script)
  stopifnot(status == 0L)
  for (table in tables) {
    file <- file.path("tabs", paste0(table, ".tex"))
    table_lines <- function(path) trimws(readLines(path), which = "right")
    stopifnot(identical(table_lines(file), table_lines(file.path(root, file))))
  }
  files <- list.files("output", full.names = TRUE)
  setNames(lapply(files, read.csv), basename(files))
}

invisible(run("scripts/03_outcomes/03_mnrega_raj_bose.R", "mnrega_raj_05_10_main_bose"))
invisible(run("scripts/03_outcomes/08_mnrega_up_bose.R",
              c("mnrega_up_05_10_main_bose", "mnrega_up_05_10_main_bose_phase_1_2_bd")))

up <- run("scripts/03_outcomes/07_mnrega_up.R",
          c("design_compliance_up", "mnrega_up_05_10_main", "mnrega_up_05_10_main_bd_districts"))
rates <- up$up_reservation_compliance.csv
stopifnot(all(rates$year == c(2005, 2010)), all(rates$female_winners == c(11001, 7708)),
          all(rates$known_winners == c(11129, 7913)), all(rates$missing_winners == c(59, 2)))

rd <- run("scripts/04_replications/07_cdm_fuzzy_rd.R", "mnrega_up_cdm_fuzzy_rd")
overall <- subset(rd$cdm_mnrega_fuzzy_rd.csv, specification == "Overall" & term == "reservation")
stopifnot(nrow(overall) == 3L, all(overall$n == c(8648, 6822, 4978)),
          all(round(overall$estimate, 4) == c(.0065, .0065, .0091)))

ols <- run("scripts/04_replications/06_cdm_spending.R", character())
fe <- subset(ols$cdm_mnrega_ols.csv, specification == "ols_fe" &
               assumption == "absent_category_zero" & grepl("_post$", outcome))
stopifnot(nrow(fe) == 3L, all(fe$n == 8687), all(is.finite(fe$std.error)))
water <- subset(ols$cdm_mnrega_local_ols.csv, term == "femalereservation" &
                  bandwidth == .1 & outcome == "nrega_water_post")
water <- water[order(water$assumption), ]
stopifnot(nrow(water) == 2L, all(water$n == c(6852, 83)),
          all(round(1000 * water$estimate, 2) == c(-.17, -12.79)),
          all(water$conf.low < 0 & water$conf.high > 0))
message("Verified the linked samples, UP compliance, and CDM comparisons.")
