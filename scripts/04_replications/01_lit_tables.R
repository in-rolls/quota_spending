# Render the literature tables in the SI from lit/tables.yaml and lit/studies/*.yaml.
# All content lives in those files; this script only typesets it.

library(here)
library(yaml)

lit_root <- Sys.getenv(
  "QUOTA_SPENDING_REVIEW_DIR",
  unset = file.path(dirname(here()), "quota_spending_review")
)
lit_dir <- file.path(lit_root, "lit")
if (!dir.exists(lit_dir)) {
  stop("Missing sibling quota_spending_review/lit directory: ", lit_dir, call. = FALSE)
}
tables <- read_yaml(file.path(lit_dir, "tables.yaml"))
study_files <- list.files(file.path(lit_dir, "studies"), pattern = "\\.yaml$", full.names = TRUE)
studies <- setNames(lapply(study_files, read_yaml), sub("\\.yaml$", "", basename(study_files)))

latex_escape <- function(x) {
     x <- gsub("\\", "\\textbackslash{}", x, fixed = TRUE)
     x <- gsub("([&%$#_{}])", "\\\\\\1", x, perl = TRUE)
     x <- gsub("~", "\\textasciitilde{}", x, fixed = TRUE)
     x <- gsub("^", "\\textasciicircum{}", x, fixed = TRUE)
     x <- gsub("“", "``", x, fixed = TRUE)
     x <- gsub("”", "''", x, fixed = TRUE)
     x <- gsub("[‘’]", "'", x, perl = TRUE)
     x <- gsub("–", "--", x, fixed = TRUE)
     x <- gsub("—", "---", x, fixed = TRUE)
     x <- gsub("…", "\\ldots{}", x, fixed = TRUE)
     x <- gsub(" ", "~", x, fixed = TRUE)
     x <- gsub("\\.\\.\\.", "\\\\ldots{}", x, perl = TRUE)
     x
}

# Break multi-paragraph cells into \newline-separated lines inside a p{} column.
cell_text <- function(cell) {
     if (is.null(cell)) return("")
     paras <- strsplit(cell$value, "\n+")[[1]]
     paste(latex_escape(trimws(paras)), collapse = " \\newline ")
}

code_row <- function(label, codes, cols) {
     vals <- vapply(cols, function(k) if (is.null(codes[[k]])) "" else latex_escape(codes[[k]]$value), "")
     paste0(paste(c(label, vals), collapse = " & "), " \\\\")
}

header_cell <- function(h) {
     lines <- strwrap(latex_escape(h), width = 8)
     paste0("\\makecell[c]{", paste0("\\textbf{", lines, "}", collapse = "\\\\"), "}")
}

render_what_women_want <- function(tab) {
     cols <- vapply(tab$columns, `[[`, "", "key")
     n <- length(cols) + 1
     body <- character()
     for (sec in tab$sections) {
          if (!is.null(sec$heading)) {
               body <- c(body, "\\addlinespace[4pt]",
                         sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", n, latex_escape(sec$heading)))
          }
          for (key in sec$studies) {
               s <- studies[[key]]
               rows <- s$preferences
               if (length(rows) == 1 && is.null(rows[[1]]$row)) {
                    body <- c(body, code_row(latex_escape(s$label), rows[[1]]$codes, cols))
               } else {
                    body <- c(body, "\\addlinespace[2pt]",
                              sprintf("\\multicolumn{%d}{l}{%s} \\\\", n, latex_escape(s$label)))
                    for (r in rows) {
                         body <- c(body, code_row(paste0("\\hspace{1em}", latex_escape(r$row)), r$codes, cols))
                    }
               }
          }
     }
     headers <- c("\\textbf{Study}", vapply(tab$columns, function(c) header_cell(c$header), ""))
     c(
          "\\begin{landscape}",
          "\\begin{table}[p]",
          "\\centering",
          "\\scriptsize",
          "\\setlength{\\tabcolsep}{1.2pt}",
          "\\renewcommand{\\arraystretch}{1.15}",
          "\\begin{threeparttable}",
          sprintf("\\caption{%s}", latex_escape(tab$caption)),
          sprintf("\\label{%s}", tab$label),
          sprintf("\\begin{tabular}{l%s}", strrep("c", length(cols))),
          "\\toprule",
          paste0(paste(headers, collapse = " & "), " \\\\"),
          "\\midrule",
          body,
          "\\bottomrule",
          "\\end{tabular}",
          "\\begin{tablenotes}[flushleft]",
          "\\footnotesize",
          unlist(tab$notes),
          "\\end{tablenotes}",
          "\\end{threeparttable}",
          "\\end{table}",
          "\\end{landscape}"
     )
}

render_literature_summary <- function(tab) {
     cols <- vapply(tab$columns, `[[`, "", "key")
     widths <- c(0.09, 0.12, 0.09, 0.07, 0.09, 0.06, 0.19, 0.21)
     colspec <- paste(sprintf(">{\\RaggedRight\\arraybackslash}p{%.2f\\linewidth}", widths), collapse = " ")
     headers <- paste0(paste(c("\\textbf{Study}",
                               vapply(tab$columns, function(c) sprintf("\\textbf{%s}", latex_escape(c$header)), "")),
                             collapse = " & "), " \\\\")
     n <- length(cols) + 1
     body <- vapply(tab$studies, function(key) {
          s <- studies[[key]]
          label <- if (is.null(s$table2_label)) s$label else s$table2_label
          cells <- vapply(cols, function(k) cell_text(s$summary[[k]]), "")
          paste0(paste(c(latex_escape(label), cells), collapse = " & "), " \\\\")
     }, "")
     # Rows cannot break across pages, and in landscape the body margins become the
     # page height, so the longest rows need narrower margins than the body text.
     c(
          "\\newgeometry{margin=0.75in}",
          "\\begin{landscape}",
          "{\\scriptsize",
          "\\setlength{\\LTleft}{0pt}",
          "\\setlength{\\LTright}{0pt}",
          "\\setlength{\\tabcolsep}{3pt}",
          "\\renewcommand{\\arraystretch}{1.1}",
          sprintf("\\begin{longtable}{%s}", colspec),
          sprintf("\\caption{%s}\\label{%s} \\\\", latex_escape(tab$caption), tab$label),
          "\\toprule", headers, "\\midrule",
          "\\endfirsthead",
          sprintf("\\multicolumn{%d}{l}{\\textit{Table \\thetable{} (continued)}} \\\\", n),
          "\\toprule", headers, "\\midrule",
          "\\endhead",
          "\\midrule",
          sprintf("\\multicolumn{%d}{r}{\\textit{Continued on next page}} \\\\", n),
          "\\endfoot",
          "\\bottomrule",
          sprintf("\\multicolumn{%d}{p{0.97\\linewidth}}{\\footnotesize %s} \\\\", n, paste(unlist(tab$notes), collapse = " ")),
          "\\endlastfoot",
          body,
          "\\end{longtable}",
          "}",
          "\\end{landscape}",
          "\\restoregeometry"
     )
}

writeLines(render_what_women_want(tables$what_women_want), here("tabs/lit_what_women_want.tex"))
writeLines(render_literature_summary(tables$literature_summary), here("tabs/lit_summary.tex"))
