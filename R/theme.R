# Shared ggplot2 visual grammar for quota_spending (canonical know_hidden/ style).

paper_palette <- c(
  muted = "grey55",
  ink = "grey20",
  accent = "#08519C"
)

theme_paper <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      plot.caption = ggplot2::element_text(hjust = 0),
      plot.title.position = "plot"
    )
}

geom_zero <- function(xintercept = 0) {
  ggplot2::geom_vline(xintercept = xintercept, colour = "grey60", linewidth = 0.3)
}

geom_estimate <- function(...) {
  ggplot2::geom_pointrange(
    ggplot2::aes(xmin = .data$lower, xmax = .data$upper), # nolint: object_usage_linter.
    shape = 16,
    size = 0.3,
    linewidth = 0.45,
    ...
  )
}

save_figure <- function(plot, stem, width = 7, height = 4.5, png = FALSE, dpi = 180) {
  dir.create(dirname(stem), showWarnings = FALSE, recursive = TRUE)
  ggplot2::ggsave(paste0(stem, ".pdf"), plot, width = width, height = height)
  if (isTRUE(png)) {
    ggplot2::ggsave(paste0(stem, ".png"), plot, width = width, height = height, dpi = dpi)
  }
  invisible(paste0(stem, ".pdf"))
}
