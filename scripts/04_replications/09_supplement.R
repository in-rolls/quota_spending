# The PDF of the supplement is the appendix of the full manuscript, with
# the original labels and cross-references retained.
pages <- pdftools::pdf_text("ms/ms.pdf")
first <- which(grepl("^\\s*Contents", pages) & grepl("S1\\s*$", pages))
stopifnot(length(first) == 1L, first > 1L)
keep <- seq.int(first, length(pages))
output <- tempfile(fileext = ".pdf")
qpdf::pdf_subset("ms/ms.pdf", keep, output = output)
stopifnot(identical(pdftools::pdf_text(output), pages[keep]))
stopifnot(file.copy(output, "ms/si.pdf", overwrite = TRUE))
unlink(output)
