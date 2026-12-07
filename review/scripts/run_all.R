# Rebuild every generated piece of the literature-review note, then the PDF.
#
# Run from the repo root: Rscript --vanilla review/scripts/run_all.R
# Set REVIEW_OCR_DIR to the folder of OCR page texts for the two scanned PDFs
# to let the quote check read them.

library(here)

run <- function(script) {
  message("== ", script)
  status <- system2("Rscript", c("--vanilla", here("review", "scripts", script)))
  if (status != 0) stop(script, " failed")
}

run("verify_quotes.R")
run("meta.R")
run("figures.R")
run("tables.R")
run("review_page.R")

old <- setwd(here("review"))
on.exit(setwd(old))
status <- system2("latexmk", c("-pdf", "-interaction=nonstopmode", "-halt-on-error", "review.tex"), stdout = FALSE)
if (status != 0) stop("latexmk failed; see review/review.log")
message("Built review/review.pdf")
