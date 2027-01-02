#!/usr/bin/env Rscript
# Staged pipeline runner for quota_spending.
# Usage:
#   Rscript --vanilla scripts/99_run_all.R --stage=outcomes
#   Rscript --vanilla scripts/99_run_all.R --stage=all   # data|design|outcomes|replications|all

args <- commandArgs(trailingOnly = TRUE)
stage_arg <- grep("^--stage=", args, value = TRUE)
stage <- if (length(stage_arg)) sub("^--stage=", "", stage_arg[1]) else "all"

stages <- list(
  data = c(
    "scripts/01_data/01_mnrega_r1.R",
    "scripts/01_data/02_mnrega_r3.R",
    "scripts/01_data/03_mnrega_r5.R",
    "scripts/01_data/04_mnrega_r6.R",
    "scripts/01_data/05_elex_raj.R",
    "scripts/01_data/06_elex_up.R",
    "scripts/01_data/07_link_mnrega.py",
    "scripts/01_data/08_join_mnrega.R",
    "scripts/01_data/09_join_shrug_lgd.R"
  ),
  design = c(
    "scripts/02_design/01_balance_raj.R",
    "scripts/02_design/02_balance_up.R",
    "scripts/02_design/03_rotation_raj.R",
    "scripts/02_design/04_rotation_up.R"
  ),
  outcomes = c(
    "scripts/03_outcomes/01_mnrega_raj.R",
    "scripts/03_outcomes/02_mnrega_raj_sim.R",
    "scripts/03_outcomes/03_mnrega_raj_bose.R",
    "scripts/03_outcomes/04_mnrega_raj_caste.R",
    "scripts/03_outcomes/05_mnrega_raj_audit.R",
    "scripts/03_outcomes/06_mnrega_raj_validation.R",
    "scripts/03_outcomes/07_mnrega_up.R",
    "scripts/03_outcomes/08_mnrega_up_bose.R",
    "scripts/03_outcomes/09_mnrega_wb.R",
    "scripts/03_outcomes/10_shrug_long_term.R",
    "scripts/03_outcomes/11_shrug_raj_caste.R"
  ),
  replications = c(
    "scripts/04_replications/01_lit_tables.R",
    "scripts/04_replications/02_chattopadhyay_duflo.R",
    "scripts/04_replications/03_narasimhan_weaver.R",
    "scripts/04_replications/04_dunning_up.R"
  )
)

run_script <- function(path) {
  message("\n>>> ", path)
  status <- if (endsWith(path, ".py")) {
    system2("uv", c("run", path))
  } else {
    system2("Rscript", c("--vanilla", path))
  }
  if (status != 0L) stop("Script failed (", status, "): ", path, call. = FALSE)
}

run_stages <- if (stage == "all") names(stages) else stage
stopifnot(all(run_stages %in% names(stages)))

for (s in run_stages) {
  for (path in stages[[s]]) run_script(path)
}
message("\nAll requested stages completed cleanly.")
