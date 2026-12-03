#' Save an isotib to a file
#'
#' The height of the image is derived from its width and the aspect ratio of
#' the figure, so the result has no surplus whitespace and needs no cropping.
#'
#' @param x An isotib, or a composition made with [iso_compose()].
#' @param file Output file. The extension picks the format: `.png`, `.pdf`,
#'   or `.svg`. PDFs are written with the Cairo device where it is available,
#'   so that any installed font can be used.
#' @param width Width in inches.
#' @param height Height in inches. Defaults to `width * iso_asp(x)`.
#' @param dpi Resolution for PNG output.
#' @param bg Background colour.
#'
#' @return `file`, invisibly.
#' @export
#'
#' @examples
#' file <- tempfile(fileext = ".png")
#' iso_save(isotib_dim(3, 4), file, width = 3)
iso_save <- function(
  x,
  file,
  width = 6,
  height = NULL,
  dpi = 300,
  bg = "white"
) {
  check_drawable(x)
  check_positive(width)
  check_positive(height)
  height <- height %||% (width * iso_asp(x))

  previous <- grDevices::dev.cur()
  open_device(file, width, height, dpi, bg)
  on.exit(
    {
      grDevices::dev.off()
      if (previous > 1) grDevices::dev.set(previous)
    },
    add = TRUE
  )
  grid::grid.draw(isotib_grob(x))
  invisible(file)
}

#' Aspect ratio of an isotib
#'
#' Returns height divided by width for the drawn figure, including labels.
#' Useful as the `fig.asp` chunk option in knitr and Quarto documents.
#'
#' @param x An isotib, or a composition made with [iso_compose()].
#'
#' @return A single number.
#' @export
#'
#' @examples
#' iso_asp(isotib_dim(3, 4))
iso_asp <- function(x) {
  check_drawable(x)
  bbox <- scene(x)$bbox
  diff(bbox$v) / diff(bbox$u)
}

open_device <- function(file, width, height, dpi, bg, call = caller_env()) {
  ext <- tolower(tools::file_ext(file))
  switch(
    ext,
    png = open_png(file, width, height, dpi, bg),
    pdf = open_pdf(file, width, height, bg),
    svg = grDevices::svg(file, width = width, height = height, bg = bg),
    cli::cli_abort(
      c(
        "{.arg file} must end in {.val .png}, {.val .pdf}, or {.val .svg}.",
        "x" = "The extension is {.val {ext}}."
      ),
      call = call
    )
  )
}

open_png <- function(file, width, height, dpi, bg) {
  if (rlang::is_installed("ragg")) {
    ragg::agg_png(file, width, height, units = "in", res = dpi, background = bg)
  } else {
    grDevices::png(file, width, height, units = "in", res = dpi, bg = bg)
  }
}

# The Cairo PDF device can use any installed font; the standard one is
# limited to the fonts built in to PDF
open_pdf <- function(file, width, height, bg) {
  if (capabilities("cairo")) {
    grDevices::cairo_pdf(file, width = width, height = height, bg = bg)
  } else {
    grDevices::pdf(file, width = width, height = height, bg = bg)
  }
}
