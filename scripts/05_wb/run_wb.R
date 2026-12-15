# Run the WB preparation, checks and analysis from any working directory.
main <- function() {
  invocation <- grep("^--file=", commandArgs(), value = TRUE)
  root <- dirname(dirname(dirname(normalizePath(sub("^--file=", "", invocation[1])))))
  source_root <- Sys.getenv("WB_LOCAL_ELECTIONS", unset = file.path(root, "../local_elections"))
  shared_root <- root
  packages <- c(
    "haven", "arrow", "dplyr", "digest", "jsonlite", "estimatr", "broom", "knitr", "ggplot2",
    "janitor", "purrr", "stringr", "sandwich"
  )
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "))
  dir.create(file.path(root, "logs"), showWarnings = FALSE)
  sink(file.path(root, "logs", "run.log"), split = TRUE)
  on.exit(sink(), add = TRUE)
  cat("Started:", format(Sys.time(), tz = "UTC"), "UTC\n")
  source(file.path(shared_root, "scripts", "05_wb", "00_common.R"))
  d <- wb_prepare(normalizePath(source_root), root, shared_root)
  d <- wb_outcomes(d, root)
  source(file.path(root, "scripts", "05_wb", "02_nadia_demand.R"))
  wb_nadia_prepare(normalizePath(source_root), root)
  source(file.path(root, "scripts", "05_wb", "05_spending_prep.R"))
  spending <- wb_spending_prepare(normalizePath(source_root), root)
  if (!"--prepare-only" %in% commandArgs(trailingOnly = TRUE)) {
    source(file.path(root, "scripts", "05_wb", "01_public_goods.R"))
    wb_public_goods(d, root)
    nadia <- wb_nadia_demand(normalizePath(source_root), root)
    source(file.path(root, "scripts", "05_wb", "03_nadia_report.R"))
    wb_nadia_report(nadia, root)
    source(file.path(root, "scripts", "05_wb", "06_spending_estimate.R"))
    estimates <- wb_spending_estimate(spending, root)
    source(file.path(root, "scripts", "05_wb", "07_spending_report.R"))
    wb_spending_report(estimates, root)
  }
  capture.output(sessionInfo(), file = file.path(root, "logs", "sessionInfo.txt"))
  cat("Completed:", format(Sys.time(), tz = "UTC"), "UTC\n")
}
main()
