# Replicate the balance and long-term exhibits from the linked panels and
# the three provider Stata archives. Keep older CSV caches out of this run.
library(here)
source(here("R/utils.R"))

run_exhibits <- function() {
  archives <- .manifest()$shrug_22
  source_dir <- Sys.getenv("SHRUG_22_DIR", unset = file.path(.cache_root(.manifest()), "shrug/2.0"))
  for (filename in names(archives)) {
    path <- file.path(source_dir, filename)
    if (!file.exists(path) ||
        digest::digest(file = path, algo = "sha256") != archives[[filename]]$sha256) {
      stop("Set SHRUG_22_DIR to the folder containing the pinned ", filename)
    }
  }

  tmp <- tempfile("shrug-")
  on.exit(unlink(tmp, recursive = TRUE))
  for (filename in names(archives)) {
    member <- archives[[filename]]$member
    path <- file.path(source_dir, filename)
    dest <- file.path(tmp, "shrug/2.0", tools::file_path_sans_ext(filename))
    dir.create(dest, recursive = TRUE)
    entries <- unzip(path, list = TRUE)
    sizes <- entries$Length[entries$Name == member]
    stopifnot(length(sizes) == 1L)
    unzip(path, files = member, exdir = dest, unzip = "internal")
    stopifnot(file.size(file.path(dest, member)) == sizes)
  }

  for (script in c("02_design/01_balance_raj.R", "02_design/02_balance_up.R",
                   "03_outcomes/10_shrug_long_term.R", "03_outcomes/13_main_figures.R",
                   "03_outcomes/14_up_population.R")) {
    status <- system2(file.path(R.home("bin"), "Rscript"),
                      shQuote(file.path("scripts", script)),
                      env = paste0("INDIA_DATA_HOME=", shQuote(tmp)))
    if (status != 0L) stop("Failed to rebuild ", script)
  }
}
run_exhibits()
