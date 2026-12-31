root <- "audits/up_returns"
expected <- read.csv(file.path(root, "comparison.csv"))
columns <- c("base", "five", "all")
values <- lapply(columns, function(scenario) {
  load_table <- function(name) {
    read.csv(file.path(root, "results", scenario, paste0(name, ".csv")))
  }
  z <- subset(load_table("works"), term == "female_res_2005TRUE")
  total <- subset(z, outcome == "total_comp_project_tot_11_14")
  full <- subset(total, sample == "full")
  common <- subset(total, sample == "common")
  road <- subset(z, sample == "full" & outcome == "connectivity_comp_project_tot_11_14")
  stopifnot(nrow(full) == 1, nrow(common) == 1, nrow(road) == 1, common$n == 23688)
  c(full$estimate, full$std.error, full$n, common$estimate, common$n, road$estimate)
})
actual <- do.call(cbind, values)
stopifnot(identical(dim(actual), c(nrow(expected), 3L)),
          all(is.finite(actual)), max(abs(actual - as.matrix(expected[columns]))) < 1e-7)
print(expected, row.names = FALSE)
