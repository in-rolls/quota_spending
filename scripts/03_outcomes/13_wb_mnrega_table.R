# 13_wb_mnrega_table.R
# Formats the West Bengal MNREGA spending summary (from tabs/wb/spending_*.csv)
# into a single manuscript-ready LaTeX appendix table.
#
# Output: tabs/mnrega_wb_main.tex

library(dplyr)
library(readr)
library(knitr)
library(kableExtra)
library(here)

prim <- read_csv(here("tabs/wb/spending_primary.csv"), show_col_types = FALSE) |>
  mutate(panel = "Primary (6 district-terms)")
sec  <- read_csv(here("tabs/wb/spending_secondary.csv"), show_col_types = FALSE) |>
  mutate(panel = "Spending categories & works")
wth  <- read_csv(here("tabs/wb/spending_within.csv"), show_col_types = FALSE) |>
  mutate(panel = "Within-GP (Nadia 2013 & 2018)")

labels <- c(
  spend                      = "Total annual spending (lakh Rs.)",
  log_spend                  = "Log(1 + annual spending)",
  spend_connectivity         = "Rural connectivity (lakh Rs.)",
  spend_water                = "Water \\& irrigation (lakh Rs.)",
  spend_land_dev             = "Land development (lakh Rs.)",
  spend_sanitation_childcare = "Sanitation \\& childcare (lakh Rs.)",
  works                      = "Annual works count"
)

tbl <- bind_rows(prim, sec, wth) |>
  transmute(
    Specification = panel,
    Outcome       = unname(labels[outcome]),
    Estimate      = sprintf("%.2f", estimate),
    SE            = sprintf("(%.2f)", std.error),
    CI_95         = sprintf("[%.2f, %.2f]", conf.low, conf.high),
    p_val         = sprintf("%.3f", p.value),
    Control_mean  = sprintf("%.2f", control_mean),
    N             = format(n, big.mark = ",")
  )

tex <- tbl |>
  select(-Specification) |>
  kable(
    format    = "latex",
    booktabs  = TRUE,
    col.names = c("Outcome", "Estimate", "CR2 SE", "95\\% CI", "$p$", "Control Mean", "N"),
    align     = c("l", "r", "r", "c", "r", "r", "r"),
    escape    = FALSE,
    caption   = "Effects of Women's Reservations on Annual MNREGA Works Spending in West Bengal (2013 and 2018 Terms)",
    label     = "mnrega_wb_main"
  ) |>
  kable_styling(latex_options = c("hold_position", "scale_down"), font_size = 9) |>
  pack_rows("Panel A: Primary (six district-terms, block & caste-term FE)", 1, 2) |>
  pack_rows("Panel B: Category spending and works count (six district-terms)", 3, 7) |>
  pack_rows("Panel C: Within-GP panel (Nadia 2013 and 2018; 178 GPs, 89 switching)", 8, 9) |>
  footnote(
    general = paste(
      "Estimates compare women-reserved minus unreserved Gram Panchayats within caste-quota x district-term",
      "and block x term fixed effects, using CR2 standard errors clustered by block (88 blocks in Panels A--B;",
      "17 blocks in Panel C). Outcomes are mean annual MNREGA r6 expenditure (completed plus ongoing) in lakh",
      "rupees over the term's fiscal years. All Holm-adjusted p-values across Panels A, B, and C exceed 0.42."
    ),
    general_title  = "Note: ",
    threeparttable = TRUE
  )

save_kable(tex, here("tabs/mnrega_wb_main.tex"))
message("Wrote tabs/mnrega_wb_main.tex")
