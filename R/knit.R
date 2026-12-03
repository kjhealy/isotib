# In knitr and Quarto documents an isotib is saved at the chunk's `fig.width`
# with its height derived from its aspect ratio, so that the figure carries no
# surplus whitespace whatever the chunk's `fig.height` or `fig.asp`.

#' @exportS3Method knitr::knit_print
knit_print.isotib <- function(x, options, ...) {
  file <- knitr::fig_path(
    ".png",
    options,
    number = next_figure_number(options$label)
  )
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  iso_save(
    x,
    file,
    width = options$fig.width %||% 6,
    dpi = options$dpi %||% 300,
    bg = options$dev.args$bg %||% "white"
  )
  # `rel_path = FALSE` keeps the path as knitr gave it, which matters when a
  # document is rendered to a different output directory
  graphic <- knitr::include_graphics(file, rel_path = FALSE)
  knitr::knit_print(graphic, options = options, ...)
}

#' @exportS3Method knitr::knit_print
knit_print.isotib_compose <- knit_print.isotib

figure_counter <- new.env(parent = emptyenv())

# Number figures within a chunk so several isotibs can be printed from one
next_figure_number <- function(label) {
  label <- label %||% "isotib"
  number <- (figure_counter[[label]] %||% 0L) + 1L
  figure_counter[[label]] <- number
  number
}
