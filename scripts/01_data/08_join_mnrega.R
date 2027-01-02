# Join the MNREGA reports to the election panels, using the links in
# data/mnrega/gp_links.parquet (07_link_mnrega.py).

library(arrow)
library(dplyr)
library(here)

# r6 lists works, r1 job cards and workers, r3 and r5 employment. 1,500 Rajasthan
# panchayats have no r5, so its columns are missing for them.
report <- function(number) {
  read_parquet(here(paste0("data/mnrega/mnrega_r", number, ".parquet"))) |>
    select(state_key, where(is.numeric) & matches("_\\d{4}$"))
}
works <- read_parquet(
  here("data/mnrega/mnrega_r6.parquet"),
  col_select = c("state_key", "state", "district", "block", "panchayat")
)
for (number in c(6, 1, 3, 5)) {
  works <- left_join(works, report(number), by = "state_key", relationship = "one-to-one")
}
stopifnot(!any(grepl("\\.[xy]$", names(works))))
links <- read_parquet(here("data/mnrega/gp_links.parquet")) |>
  select(state, election_year, election_key, state_key, state_key_after_split, name_share)

# A panchayat whose block was split has its later years in a second row. No year is
# filled in both rows of any report, so each missing value comes from the other row.
works_by_link <- function(links) {
  first <- links |> left_join(select(works, -state), by = "state_key", relationship = "many-to-one")
  later <- works[match(links$state_key_after_split, works$state_key), ]
  years <- grep("_\\d{4}$", names(works), value = TRUE)
  first[years] <- Map(coalesce, first[years], later[years])
  first
}

join_works <- function(seats, key, state_name, year) {
  works_by_link(filter(links, state == state_name, election_year == year)) |>
    select(-election_year) |>
    inner_join(seats, y = _, by = setNames("election_key", key), relationship = "one-to-one")
}

read_raj <- function(file) read_parquet(here("data/raj", file))
read_up <- function(file) read_parquet(here("data/up", file))
source(here("R/utils.R"))
seats <- read_parquet(raj_path("data/release/sarpanch_source_records.parquet"))

joined <- list(
  "raj/mnrega_elex_raj_05_10" = join_works(read_raj("elex_raj_05_10.parquet"), "key_2010", "RAJASTHAN", 2010),
  "raj/mnrega_elex_raj_05_20" = join_works(read_raj("elex_raj_05_20.parquet"), "key_2010", "RAJASTHAN", 2010),
  "raj/mnrega_elex_raj_15" = join_works(filter(seats, year == 2015), "source_id", "RAJASTHAN", 2015),
  "raj/mnrega_elex_raj_20" = join_works(filter(seats, year == 2020), "source_id", "RAJASTHAN", 2020),
  "up/mnrega_elex_up_05_10" = join_works(read_up("up_05_10.parquet"), "key_2010", "UTTAR PRADESH", 2010),
  "up/mnrega_elex_up_05_21" = join_works(read_up("up_05_21.parquet"), "key_2010", "UTTAR PRADESH", 2010)
)
for (name in names(joined)) {
  write_parquet(joined[[name]], here("data", paste0(name, ".parquet")))
  message(name, ": ", format(nrow(joined[[name]]), big.mark = ","), " panchayats")
}
