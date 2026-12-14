#!/usr/bin/env Rscript
# Review and apply literature-table audit proposals in lit/studies/*.yaml.
#
# Browser app (Shiny):
#   Rscript --vanilla lit/review.R
# Apply accepted decisions to `value`:
#   Rscript --vanilla lit/review.R --apply

suppressPackageStartupMessages({
  library(cli)
  library(pdftools)
  library(shiny)
  library(stringr)
  library(yaml)
})

lit_dir <- function() {
  if (dir.exists("lit/studies")) return(normalizePath("lit", mustWork = TRUE))
  if (dir.exists("studies")) return(normalizePath(".", mustWork = TRUE))
  stop("Cannot find lit/studies directory.", call. = FALSE)
}

flagged_statuses <- c("mismatch", "unverifiable")
decision_choices <- c("undecided", "accept", "reject", "study")
kind_labels <- c(
  change = "Change to the printed table",
  fill = "Fill an empty cell in the printed table",
  judgement = "No proposal: the auditor could not verify this; your call",
  same = "Value unchanged: the note raises a separate point",
  extra = "New audit field, not printed in the table"
)

load_study <- function(key, root = lit_dir()) {
  read_yaml(file.path(root, "studies", paste0(key, ".yaml")))
}

save_study <- function(key, data, root = lit_dir()) {
  write_yaml(data, file.path(root, "studies", paste0(key, ".yaml")))
}

study_order <- function(root = lit_dir()) {
  tables <- read_yaml(file.path(root, "tables.yaml"))
  w_studies <- unlist(lapply(tables$what_women_want$sections, function(s) s$studies), use.names = FALSE)
  s_studies <- unlist(tables$literature_summary$studies, use.names = FALSE)
  unique(c(w_studies, s_studies))
}

printed_columns <- function(root = lit_dir()) {
  tables <- read_yaml(file.path(root, "tables.yaml"))
  vapply(tables$literature_summary$columns, function(c) c$key, character(1))
}

extract_cells <- function(study) {
  out <- list()
  prefs <- study$preferences
  if (!is.null(prefs)) {
    for (i in seq_along(prefs)) {
      p <- prefs[[i]]
      row_lbl <- if (!is.null(p$row) && nzchar(p$row)) paste0(p$row, " \u00b7 ") else ""
      for (col in names(p$codes)) {
        out[[length(out) + 1L]] <- list(
          path = list(section = "preferences", idx = i, col = col),
          label = paste0("Table 1 \u00b7 ", row_lbl, col),
          cell = p$codes[[col]]
        )
      }
    }
  }
  if (!is.null(study$summary)) {
    for (col in names(study$summary)) {
      out[[length(out) + 1L]] <- list(
        path = list(section = "summary", idx = NULL, col = col),
        label = paste0("Table 2 \u00b7 ", col),
        cell = study$summary[[col]]
      )
    }
  }
  out
}

classify_cell_kind <- function(path, cell, printed) {
  if (identical(path$section, "summary") && !(path$col %in% printed)) {
    return("extra")
  }
  if (is.null(cell$proposed)) {
    return("judgement")
  }
  val_chr <- if (is.null(cell$value)) "" else as.character(cell$value)
  if (identical(as.character(cell$proposed), val_chr)) {
    return("same")
  }
  if (!nzchar(val_chr)) "fill" else "change"
}

norm_text <- function(s) {
  if (is.null(s) || is.na(s)) return("")
  x <- as.character(s)
  repl <- c(
    "\u201c" = "\"", "\u201d" = "\"", "\u2018" = "'", "\u2019" = "'",
    "\ufb00" = "ff", "\ufb01" = "fi", "\ufb02" = "fl", "\ufb03" = "ffi",
    "\u2013" = "-", "\u2014" = "-", "\u00ad" = "",
    "\u00a2 " = "ffi", "\u00a2" = "ffi", "\u00a4" = "ff", "\u2026" = "fi"
  )
  for (k in names(repl)) x <- gsub(k, repl[[k]], x, fixed = TRUE)
  x <- gsub("-", "", x, fixed = TRUE)
  tolower(str_squish(x))
}

printed_numbers <- function(texts) {
  lapply(texts, function(t) {
    lines <- trimws(strsplit(t, "\n", fixed = TRUE)[[1]])
    lines <- lines[nzchar(lines)]
    edge <- unique(c(head(lines, 3L), tail(lines, 3L)))
    nums <- unlist(str_extract_all(edge, "(?:^|\\s)(\\d{1,4})(?:\\s|$)"))
    unique(as.integer(trimws(nums)))
  })
}

physical_page <- function(p, numbers, appendix = FALSE) {
  n <- length(numbers)
  if (n == 0L) return(list(page = NA_integer_, exact = FALSE))
  diffs <- unlist(lapply(seq_len(n), function(i) {
    if (length(numbers[[i]]) == 0L) integer() else i - numbers[[i]]
  }))
  offset <- if (length(diffs) > 0L) {
    tab <- sort(table(diffs), decreasing = TRUE)
    as.integer(names(tab)[1])
  } else {
    0L
  }
  hits <- which(vapply(numbers, function(ks) p %in% ks, logical(1)))
  if (length(hits) > 0L) {
    chosen <- if (appendix) tail(hits, 1L) else hits[which.min(abs(hits - p - offset))]
    return(list(page = as.integer(chosen), exact = TRUE))
  }
  for (guess in c(p + offset, p)) {
    if (!is.na(guess) && guess >= 1L && guess <= n) {
      return(list(page = as.integer(guess), exact = FALSE))
    }
  }
  list(page = NA_integer_, exact = FALSE)
}

cited_pages <- function(source_str, numbers) {
  if (is.null(source_str) || !nzchar(source_str) || length(numbers) == 0L) return(list())
  out <- list()
  seen <- integer()
  clauses <- strsplit(source_str, ";", fixed = TRUE)[[1]]
  for (cl in clauses) {
    m_pdf <- str_match_all(cl, "pdf pp?\\. ?(\\d+)")[[1]]
    if (nrow(m_pdf) > 0L) {
      for (p in as.integer(m_pdf[, 2])) {
        if (!(p %in% seen) && p >= 1L && p <= length(numbers)) {
          out[[length(out) + 1L]] <- list(label = paste0("pdf p. ", p), page = p, exact = TRUE)
          seen <- c(seen, p)
        }
      }
    }
    rest <- gsub("pdf pp?\\. ?[0-9 ,\\-\u2013]+", "", cl)
    m_all <- str_match_all(rest, "pp?\\. ?(\\d+)((?:\\s*[,\\-\u2013]\\s*\\d+)*)")[[1]]
    if (nrow(m_all) > 0L) {
      app <- grepl("appendix", rest, ignore.case = TRUE)
      for (r in seq_len(nrow(m_all))) {
        nums <- c(as.integer(m_all[r, 2]), as.integer(str_extract_all(m_all[r, 3], "\\d+")[[1]]))
        for (p in nums[!is.na(nums)]) {
          res <- physical_page(p, numbers, appendix = app)
          if (!is.na(res$page) && !(res$page %in% seen)) {
            out[[length(out) + 1L]] <- list(label = paste0("p. ", p), page = res$page, exact = res$exact)
            seen <- c(seen, res$page)
          }
        }
      }
    }
  }
  out
}

extract_quotes <- function(note) {
  if (is.null(note) || !nzchar(note)) return(character())
  curly <- str_match_all(note, "\u201c([^\u201c\u201d]+)\u201d")[[1]]
  q1 <- if (nrow(curly) > 0L) curly[, 2] else character()
  stripped <- gsub("\u201c[^\u201c\u201d]*\u201d", " ", note)
  parts <- strsplit(stripped, "\"", fixed = TRUE)[[1]]
  q2 <- if (length(parts) >= 2L) parts[seq(2L, length(parts), by = 2L)] else character()
  qs <- c(q1, q2)
  qs[nchar(trimws(qs)) >= 25L]
}

quote_hits <- function(note, norm_pages) {
  qs <- extract_quotes(note)
  if (length(qs) == 0L || length(norm_pages) == 0L) return(list())
  lapply(qs, function(q) {
    segs <- strsplit(q, "\\.\\.\\.|\u2026|\\[[^\\]]*\\]")[[1]]
    segs <- vapply(segs, function(x) gsub("^[ .,;:]+|[ .,;:]+$", "", norm_text(x)), character(1))
    segs <- substr(segs[nchar(segs) >= 15L], 1L, 80L)
    page <- NA_integer_
    if (length(segs) > 0L) {
      for (i in seq_along(norm_pages)) {
        if (all(vapply(segs, function(s) grepl(s, norm_pages[i], fixed = TRUE), logical(1)))) {
          page <- i
          break
        }
      }
      if (is.na(page)) {
        for (i in seq_along(norm_pages)) {
          win <- paste(norm_pages[i], if (i < length(norm_pages)) norm_pages[i + 1L] else "")
          if (all(vapply(segs, function(s) grepl(s, win, fixed = TRUE), logical(1)))) {
            page <- i
            break
          }
        }
      }
    }
    list(quote = q, page = page)
  })
}

apply_decisions <- function(root = lit_dir()) {
  changed <- c(corrected = 0L, `confirmed-by-author` = 0L)
  for (key in study_order(root)) {
    study <- load_study(key, root)
    touched <- FALSE
    for (item in extract_cells(study)) {
      c <- item$cell
      if (!(is.character(c$status) && c$status %in% flagged_statuses)) next
      dec <- c$decision
      if (identical(dec, "accept")) {
        c$previous <- c$value
        c$value <- if (!is.null(c$final)) c$final else (if (!is.null(c$proposed)) c$proposed else "")
        c$status <- "corrected"
        cli_alert_info("{key} {item$label}: {c$previous} -> {c$value}")
        changed["corrected"] <- changed["corrected"] + 1L
        touched <- TRUE
      } else if (identical(dec, "reject")) {
        c$status <- "confirmed-by-author"
        changed["confirmed-by-author"] <- changed["confirmed-by-author"] + 1L
        touched <- TRUE
      }
      if (identical(item$path$section, "preferences")) {
        study$preferences[[item$path$idx]]$codes[[item$path$col]] <- c
      } else {
        study$summary[[item$path$col]] <- c
      }
    }
    if (touched) save_study(key, study, root)
  }
  if (sum(changed) == 0L) {
    cli_alert_info("Nothing to apply.")
  } else {
    cli_alert_success("Applied {changed['corrected']} corrections, {changed['confirmed-by-author']} rejections.")
  }
  invisible(changed)
}

run_review_app <- function(root = lit_dir()) {
  papers_dir <- file.path(root, "papers")
  if (dir.exists(papers_dir)) addResourcePath("papers", papers_dir)

  order_keys <- study_order(root)
  printed <- printed_columns(root)
  pdf_cache <- new.env(parent = emptyenv())

  get_pdf_index <- function(pdf_name) {
    if (is.null(pdf_name) || !nzchar(pdf_name)) return(list(numbers = list(), texts = character()))
    p <- file.path(papers_dir, pdf_name)
    if (!file.exists(p)) return(list(numbers = list(), texts = character()))
    if (!exists(pdf_name, envir = pdf_cache, inherits = FALSE)) {
      raw_txt <- pdf_text(p)
      assign(
        pdf_name,
        list(numbers = printed_numbers(raw_txt), texts = vapply(raw_txt, norm_text, character(1))),
        envir = pdf_cache
      )
    }
    get(pdf_name, envir = pdf_cache, inherits = FALSE)
  }

  ui <- fluidPage(
    titlePanel("Literature Table Audit Review"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        uiOutput("progress_ui"),
        selectInput("study_pick", "Study", choices = c("All", order_keys), selected = "All"),
        radioButtons("table_pick", "Table", choices = c("Both", "Table 1", "Table 2"), inline = TRUE),
        checkboxGroupInput(
          "kind_pick", "Show",
          choices = setNames(names(kind_labels), unname(kind_labels)),
          selected = c("change", "fill", "judgement", "same")
        ),
        checkboxGroupInput(
          "state_pick", "Decision",
          choices = decision_choices,
          selected = c("undecided", "study")
        )
      ),
      mainPanel(
        width = 9,
        helpText(
          "Each card is one flagged cell. Accept replaces the value with the text below; ",
          "Reject keeps the current value. Run `Rscript --vanilla lit/review.R --apply` to apply."
        ),
        uiOutput("cards_ui")
      )
    )
  )

  server <- function(input, output, session) {
    refresh <- reactiveVal(0L)

    all_flagged <- reactive({
      refresh()
      studies <- setNames(lapply(order_keys, load_study, root = root), order_keys)
      items <- list()
      for (k in order_keys) {
        for (it in extract_cells(studies[[k]])) {
          if (is.character(it$cell$status) && it$cell$status %in% flagged_statuses) {
            it$key <- k
            it$study <- studies[[k]]
            it$kind <- classify_cell_kind(it$path, it$cell, printed)
            it$decision <- if (!is.null(it$cell$decision)) it$cell$decision else "undecided"
            items[[length(items) + 1L]] <- it
          }
        }
      }
      items
    })

    output$progress_ui <- renderUI({
      items <- all_flagged()
      decided <- sum(vapply(items, function(x) x$decision != "undecided", logical(1)))
      tags$p(tags$strong(sprintf("%d / %d decided", decided, length(items))))
    })

    output$cards_ui <- renderUI({
      items <- all_flagged()
      keep <- Filter(function(it) {
        (input$study_pick == "All" || it$key == input$study_pick) &&
          (input$table_pick == "Both" || startsWith(it$label, input$table_pick)) &&
          (it$kind %in% input$kind_pick) &&
          (it$decision %in% input$state_pick)
      }, items)
      if (length(keep) == 0L) return(tags$p("No flagged cells match the current filters."))

      lapply(seq_along(keep), function(idx) {
        it <- keep[[idx]]
        c <- it$cell
        pdf_name <- it$study$pdf
        pidx <- get_pdf_index(pdf_name)
        pgs <- cited_pages(c$source, pidx$numbers)
        qhits <- quote_hits(c$note, pidx$texts)
        cid <- paste0("card_", idx)

        observeEvent(input[[paste0(cid, "_save")]], {
          fresh <- load_study(it$key, root)
          cell <- if (identical(it$path$section, "preferences")) {
            fresh$preferences[[it$path$idx]]$codes[[it$path$col]]
          } else {
            fresh$summary[[it$path$col]]
          }
          cell$decision <- NULL
          cell$final <- NULL
          cell$comment <- NULL
          dec <- input[[paste0(cid, "_dec")]]
          if (!identical(dec, "undecided")) cell$decision <- dec
          if (identical(dec, "accept")) cell$final <- input[[paste0(cid, "_final")]]
          cmt <- trimws(input[[paste0(cid, "_cmt")]])
          if (nzchar(cmt)) cell$comment <- cmt
          if (identical(it$path$section, "preferences")) {
            fresh$preferences[[it$path$idx]]$codes[[it$path$col]] <- cell
          } else {
            fresh$summary[[it$path$col]] <- cell
          }
          save_study(it$key, fresh, root)
          refresh(refresh() + 1L)
        }, ignoreInit = TRUE, once = TRUE)

        wellPanel(
          tags$h4(paste0(it$study$label, " — ", it$label)),
          tags$p(tags$em(toupper(kind_labels[[it$kind]]))),
          tags$p(tags$strong("Current: "), if (is.null(c$value) || !nzchar(c$value)) "(blank)" else c$value),
          if (!is.null(c$proposed)) tags$p(tags$strong("Proposed: "), as.character(c$proposed)),
          tags$p(tags$strong("Source: "), if (is.null(c$source)) "(none)" else c$source),
          if (length(pgs) > 0L && !is.null(pdf_name)) {
            tags$div(lapply(pgs, function(pg) {
              tags$a(
                href = paste0("papers/", utils::URLencode(pdf_name), "#page=", pg$page),
                target = "_blank",
                class = "btn btn-default btn-xs",
                style = "margin-right: 6px; margin-bottom: 6px;",
                sprintf("%s %s pdf %d", pg$label, if (pg$exact) "\u2192" else "\u2248", pg$page)
              )
            }))
          },
          if (length(qhits) > 0L) {
            tags$ul(lapply(qhits, function(qh) {
              short <- paste0(substr(qh$quote, 1L, 70L), if (nchar(qh$quote) > 70L) "\u2026" else "")
              msg <- if (!is.na(qh$page)) {
                sprintf("Quote found on pdf p. %d: %s", qh$page, short)
              } else {
                sprintf("Quote not found in PDF text: %s", short)
              }
              tags$li(msg)
            }))
          },
          if (!is.null(c$note) && nzchar(c$note)) tags$details(tags$summary("Full evidence"), tags$pre(c$note)),
          radioButtons(
            paste0(cid, "_dec"), "Decision",
            choices = decision_choices, selected = it$decision, inline = TRUE
          ),
          textAreaInput(
            paste0(cid, "_final"), "Text to apply if accepted",
            value = if (!is.null(c$final)) c$final else (if (!is.null(c$proposed)) c$proposed else ""),
            width = "100%"
          ),
          textAreaInput(
            paste0(cid, "_cmt"), "Comment",
            value = if (!is.null(c$comment)) c$comment else "",
            width = "100%"
          ),
          actionButton(paste0(cid, "_save"), "Save", class = "btn-primary")
        )
      })
    })
  }

  runApp(shinyApp(ui, server))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if ("--apply" %in% args) {
    apply_decisions()
  } else {
    run_review_app()
  }
}
