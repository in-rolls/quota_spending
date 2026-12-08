#!/usr/bin/env Rscript
# Staged pipeline runner for quota_spending.
# Usage:
#   Rscript --vanilla scripts/run_all.R --stage=outcomes
#   Rscript --vanilla scripts/run_all.R --stage=all   # data|balance|outcomes|replications|test|all

args <- commandArgs(trailingOnly = TRUE)
stage_arg <- grep("^--stage=", args, value = TRUE)
stage <- if (length(stage_arg)) sub("^--stage=", "", stage_arg[1]) else "all"

stages <- list(
  data = c(
    "scripts/01_data/01a_r1_mnrega_prep.R",
    "scripts/01_data/01b_r3_mnrega_prep.R",
    "scripts/01_data/01c_r6_mnrega_prep.R",
    "scripts/01_data/01d_r5_mnrega_prep.R",
    "scripts/01_data/02a_raj_elex_prep_join.R",
    "scripts/01_data/02b_up_elex_prep_join.R",
    "scripts/01_data/03a_raj_elex_mnrega_join.R",
    "scripts/01_data/03b_up_elex_mnrega_join.R",
    "scripts/01_data/04_lgd_shrug_elex_join.R",
    "scripts/01_data/04c_raj_delim.R",
    "scripts/01_data/06c_prepare_cdm.R"
  ),
  balance = c(
    "scripts/02_balance_elections/05a_raj_balance.R",
    "scripts/02_balance_elections/05b_up_balance.R",
    "scripts/02_balance_elections/06a_raj_elex_analysis.R",
    "scripts/02_balance_elections/06b_up_elex_analysis.R"
  ),
  outcomes = c(
    "scripts/03_outcomes/01_raj_main_mnrega.R",
    "scripts/03_outcomes/02_raj_mnrega_sim.R",
    "scripts/03_outcomes/03_up_main_mnrega.R",
    "scripts/03_outcomes/04_up_cdm_spending.R",
    "scripts/03_outcomes/05_up_cdm_fuzzy_rd.R",
    "scripts/03_outcomes/06_raj_bd_mnrega.R",
    "scripts/03_outcomes/07_up_bd_mnrega.R",
    "scripts/03_outcomes/08_antyodaya_long_term.R",
    "scripts/03_outcomes/09_raj_mnrega_validation.R",
    "scripts/03_outcomes/10_raj_caste_mnrega.R",
    "scripts/03_outcomes/11_raj_caste_antyodaya.R",
    "scripts/03_outcomes/12_raj_social_audit.R"
  ),
  replications = c(
    "scripts/04_replications/01_c_d_rep.R",
    "scripts/04_replications/02_narasimhan_weaver.R",
    "scripts/04_replications/03_up_elex_dunning.R",
    "scripts/04_replications/04_lit_tables.R"
  )
)

run_script <- function(path) {
  message("\n>>> ", path)
  status <- system2("Rscript", c("--vanilla", path))
  if (status != 0L) stop("Script failed (", status, "): ", path, call. = FALSE)
}

run_stages <- if (stage == "all") c(names(stages), "test") else stage
stopifnot(all(run_stages %in% c(names(stages), "test")))

for (s in run_stages) {
  if (s == "test") {
    for (tf in sort(list.files("tests/testthat", pattern = "^test-.*\\.R$", full.names = TRUE))) {
      run_script(tf)
    }
  } else {
    for (path in stages[[s]]) run_script(path)
  }
}
message("\nAll requested stages completed cleanly.")
