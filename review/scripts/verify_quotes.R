# Check that every coded quote occurs verbatim in a PDF of the study.
#
# This is the second route to the coded quotes: coders found them; this script
# looks each one up again in the text of every version we hold, after
# normalising spacing, quote marks, dashes and ligatures. A quote found in no
# version is a coding error until shown otherwise.

library(tidyverse)
library(here)

source(here("review", "scripts", "coding.R"))

papers_dir <- here("lit", "papers")
ocr_dirs <- c(
  ban_rao_2008_edcc.pdf = "ban_rao_2008_edcc",
  deininger_jin_nagarajan_singh_2022_jds.pdf = "deininger_jin_nagarajan_singh_2022_jds"
)
ocr_root <- Sys.getenv("REVIEW_OCR_DIR", unset = NA)

normalise_text <- function(x) {
  x |>
    str_replace_all("[‘’‚′`]", "'") |>
    str_replace_all("[“”„″]", "\"") |>
    str_replace_all("[‐-―−]", "-") |>
    str_replace_all("ﬁ", "fi") |>
    str_replace_all("ﬂ", "fl") |>
    str_replace_all("ﬀ", "ff") |>
    str_replace_all("-\\s+", "-") |>
    str_replace_all("[^[:alnum:]']+", " ") |>
    str_squish() |>
    str_to_lower()
}

pdf_text <- function(file) {
  path <- file.path(papers_dir, file)
  ocr <- ocr_dirs[file]
  if (!is.na(ocr) && !is.na(ocr_root) && dir.exists(file.path(ocr_root, ocr))) {
    txt <- list.files(file.path(ocr_root, ocr), pattern = "\\.txt$", full.names = TRUE) |>
      map_chr(\(f) paste(read_lines(f), collapse = " "))
    return(paste(txt, collapse = " "))
  }
  if (!file.exists(path)) return(NA_character_)
  # Layout mode keeps tables intact but interleaves two-column pages; raw mode
  # follows reading order. Search both.
  modes <- list(c("-layout"), c("-raw"))
  map_chr(modes, \(m) paste(system2("pdftotext", c(m, shQuote(path), "-"), stdout = TRUE, stderr = FALSE), collapse = " ")) |>
    paste(collapse = " ")
}

# A long quote can straddle a page break or footnote, so test a quote by its
# leading and trailing 8-word windows as well as in full.
quote_found <- function(quote, text) {
  q <- normalise_text(quote)
  if (str_detect(text, fixed(q))) return("full")
  words <- str_split_1(q, " ")
  if (length(words) < 12) return("missing")
  head_ok <- str_detect(text, fixed(paste(head(words, 8), collapse = " ")))
  tail_ok <- str_detect(text, fixed(paste(tail(words, 8), collapse = " ")))
  if (head_ok && tail_ok) "ends" else if (head_ok || tail_ok) "partial" else "missing"
}

verify_quotes <- function(codings = read_codings()) {
  versions <- tidy_versions(codings)
  texts <- versions |>
    distinct(file) |>
    mutate(text = map_chr(file, \(f) normalise_text(coalesce(pdf_text(f), ""))))
  study_text <- versions |>
    left_join(texts, by = "file") |>
    summarise(text = paste(text, collapse = " "), .by = key)

  tidy_quotes(codings) |>
    left_join(study_text, by = "key") |>
    mutate(match = map2_chr(quote, coalesce(text, ""), quote_found)) |>
    select(-text)
}

if (sys.nframe() == 0) {
  checked <- verify_quotes()
  print(count(checked, match))
  checked |>
    filter(match %in% c("missing", "partial")) |>
    select(key, block, version, page, quote) |>
    mutate(quote = str_trunc(quote, 90)) |>
    print(n = Inf)
  write_csv(checked, here("review", "output", "quote_checks.csv"))
}
