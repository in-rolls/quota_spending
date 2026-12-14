library(testthat)

root <- normalizePath(file.path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(root, "lit", "review.R"))

test_that("lit/review.R loads study order, printed columns, and study YAMLs", {
  lit_path <- file.path(root, "lit")
  order_keys <- study_order(lit_path)
  expect_gt(length(order_keys), 10L)
  expect_gt(length(printed_columns(lit_path)), 3L)

  first_study <- load_study(order_keys[1], lit_path)
  cells <- extract_cells(first_study)
  expect_gt(length(cells), 0L)
})

test_that("norm_text, physical_page, cited_pages, and quote_hits work cleanly", {
  expect_equal(norm_text("T-tests in \ufb01eld"), "ttests in field")
  nums <- list(integer(), 101L, 102L, 103L)
  expect_equal(physical_page(102L, nums)$page, 3L)
  expect_true(physical_page(102L, nums)$exact)

  pgs <- cited_pages("p. 102; pdf p. 1", nums)
  expect_equal(vapply(pgs, `[[`, integer(1), "page"), c(3L, 1L))

  note <- "As noted: \"we find strong evidence of reservation effects across villages\" in Table 2."
  hits <- quote_hits(note, c("intro page", "we find strong evidence of reservation effects across villages"))
  expect_equal(length(hits), 1L)
  expect_equal(hits[[1]]$page, 2L)
})
