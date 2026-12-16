# ------------------------------------------------------------------------------
# Reanalysis of Chattopadhyay & Duflo (2004) West Bengal (Birbhum) drinking-
# water and road outcomes from the original replication .dta files:
#   - data/c_d_rep/womenpolicymakers_parta.dta (GP reservation status, N = 166)
#   - data/c_d_rep/womenpolicymakers_partc.dta (village infrastructure, N = 498)
#   - data/c_d_rep/womenpolicymakers_partd.dta (village road condition, N = 498)
#
# Reproduces:
#   1. 2x2 decomposition: (Private vs. Public vs. GP-project) x (Built vs.
#      Repaired) drinking-water facilities in the N = 322 non-Pradhan villages
#      (161 GPs, GP-clustered SEs), plus baseline stock (avail - built).
#   2. Concentration / trimming sensitivity leaving out the top k = 1, 2, 3, 5
#      highest-count GPs in each arm (matches Imai's QSS women.csv check:
#      +9.25 -> +3.84 at k = 3/arm).
#   3. Full-sample check (including Pradhan villages, N = 498) and road
#      condition (good/moderate).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(cli)
  library(dplyr)
  library(fixest)
  library(haven)
  library(here)
  library(tibble)
})

zero_na <- function(x) coalesce(as.numeric(x), 0)

summarise_outcome <- function(df, var, label = var) {
  x_r <- df[[var]][df$womres == 1L]
  x_u <- df[[var]][df$womres == 0L]
  fit <- feols(stats::reformulate("womres", var), data = df, vcov = ~gpnum)
  tibble(
    outcome = label,
    res_mean = mean(x_r, na.rm = TRUE),
    res_med = stats::median(x_r, na.rm = TRUE),
    unr_mean = mean(x_u, na.rm = TRUE),
    unr_med = stats::median(x_u, na.rm = TRUE),
    diff = as.numeric(coef(fit)["womres"]),
    se = as.numeric(se(fit)["womres"]),
    p_value = as.numeric(pvalue(fit)["womres"]),
    max_val = max(df[[var]], na.rm = TRUE)
  )
}

main <- function() {
  cli_h1("05_cd_wb_water_audit: C&D (2004) Birbhum drinking-water & road audit")

  pa <- read_dta(here("data/c_d_rep/womenpolicymakers_parta.dta")) |>
    transmute(gpnum, womres = as.integer(.data$womres == 1))

  pc_all <- read_dta(here("data/c_d_rep/womenpolicymakers_partc.dta")) |>
    inner_join(pa, by = "gpnum") |>
    filter(!is.na(.data$womres)) |>
    mutate(
      pvt_built = zero_na(.data$wwprbt) + zero_na(.data$twprbt),
      pvt_repair = zero_na(.data$wwprrt) + zero_na(.data$twprrt),
      pvt_total = .data$pvt_built + .data$pvt_repair,
      pub_built = zero_na(.data$wwpubt) + zero_na(.data$twpubt),
      pub_repair = zero_na(.data$wwpurt) + zero_na(.data$twpurt),
      pub_total = .data$pub_built + .data$pub_repair,
      gp_built = zero_na(.data$twgpbt),
      gp_repair = zero_na(.data$twgprt),
      pubgp_built = .data$pub_built + .data$gp_built,
      pubgp_repair = .data$pub_repair + .data$gp_repair,
      pubgp_total = .data$pubgp_built + .data$pubgp_repair,
      tot_built = .data$pvt_built + .data$pub_built,
      tot_repair = .data$pvt_repair + .data$pub_repair,
      # Matches Imai's QSS women.csv water variable (C.4a + C.4b + C.5a + C.5b)
      water_imai = .data$pvt_total + .data$pub_total,
      # Including GP-project tubewells (C.5c)
      water_all = .data$water_imai + .data$gp_built + .data$gp_repair,
      pvt_base = pmax(zero_na(.data$wwprat) + zero_na(.data$twprat) - .data$pvt_built, 0),
      pub_base = pmax(
        zero_na(.data$wwpuat) + zero_na(.data$twpuat) + zero_na(.data$twgpat) - .data$pubgp_built,
        0
      )
    )

  # Primary C&D Table V sample: 2 non-Pradhan villages per GP (N = 322, 161 GPs)
  pc <- pc_all |> filter(.data$villnum %in% c(2, 3))

  cli_h2("1. 2x2 Decomposition (N = {nrow(pc)} non-Pradhan villages, {n_distinct(pc$gpnum)} GPs)")
  decomp_vars <- c(
    water_imai = "All water (C.4a-b, C.5a-b; Imai def.)",
    water_all = "All water (+ GP-project C.5c)",
    tot_built = "All new construction",
    tot_repair = "All repairs",
    pvt_built = "Private: new built",
    pvt_repair = "Private: repairs",
    pub_built = "Public: new built",
    pub_repair = "Public: repairs",
    pubgp_built = "Public + GP: new built",
    pubgp_repair = "Public + GP: repairs",
    pubgp_total = "Public + GP: total",
    pvt_base = "Baseline stock: private",
    pub_base = "Baseline stock: public + GP"
  )
  decomp_tbl <- lapply(names(decomp_vars), function(v) {
    summarise_outcome(pc, v, decomp_vars[[v]])
  }) |> bind_rows()
  print(decomp_tbl, n = 20, width = 120)

  cli_h2("2. Sensitivity to trimming top k highest-count GPs in each arm")
  gp_means <- pc |>
    summarise(
      mean_w = mean(.data$water_imai),
      sum_w = sum(.data$water_imai),
      womres = first(.data$womres),
      .by = "gpnum"
    ) |>
    arrange(desc(.data$womres), desc(.data$mean_w))

  trim_tbl <- lapply(c(0L, 1L, 2L, 3L, 5L), function(k) {
    drop_r <- gp_means |> filter(.data$womres == 1L) |> slice_head(n = k) |> pull("gpnum")
    drop_u <- gp_means |> filter(.data$womres == 0L) |> slice_head(n = k) |> pull("gpnum")
    sub <- pc |> filter(!(.data$gpnum %in% c(drop_r, drop_u)))
    summarise_outcome(sub, "water_imai", sprintf("Trim k = %d GP/arm (N = %d vill, %d GPs)", k, nrow(sub), n_distinct(sub$gpnum)))
  }) |> bind_rows()
  print(trim_tbl, width = 120)

  cli_h2("3. Full sample (incl. Pradhan villages, N = {nrow(pc_all)}) & road condition")
  full_tbl <- bind_rows(
    summarise_outcome(pc_all, "water_all", "All villages: water_all"),
    summarise_outcome(pc_all, "pubgp_total", "All villages: public + GP water")
  )
  pd <- read_dta(here("data/c_d_rep/womenpolicymakers_partd.dta")) |>
    inner_join(pa, by = "gpnum") |>
    filter(!is.na(.data$womres), .data$villnum %in% c(2, 3), .data$vroad %in% c(1, 2, 3)) |>
    mutate(road_good = as.integer(.data$vroad %in% c(1, 2)))
  road_tbl <- summarise_outcome(pd, "road_good", "Non-Pradhan: road good/moderate")
  print(bind_rows(full_tbl, road_tbl), width = 120)

  cli_h2("4. Rajasthan road reversal exact test (C&D Tables I & V, N = 100 hamlets)")
  # C&D Table V reports 0.90 (N = 40 reserved) vs 0.98 (N = 60 unreserved) -> 36/40 vs 59/60
  raj_mat <- matrix(c(36L, 4L, 59L, 1L), nrow = 2L, byrow = TRUE,
                    dimnames = list(c("Reserved", "Unreserved"), c("Good", "Bad")))
  ft <- stats::fisher.test(raj_mat)
  print(tibble(
    outcome = "Rajasthan good road condition (Table V)",
    res_good = "36/40 (0.900)",
    unr_good = "59/60 (0.983)",
    diff = 36 / 40 - 59 / 60,
    fisher_p = ft$p.value
  ), width = 120)
}

if (sys.nframe() == 0L) main()
