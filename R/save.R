#' Save an isotib to a file
#'
#' `iso_save()` calculates the height of the image from its width and the aspect
#' ratio of the figure. Thus the result has no surplus whitespace and needs no
#' cropping.
#'
#' @param x An isotib, or a composition made with [iso_compose()].
#' @param file Output file, or a vector of files to write the same figure in
#'   several formats. The extension sets the format: `.png`, `.pdf`, or `.svg`.
#'   `iso_save()` writes PDFs with the Cairo device where it works, so that any
#'   installed font is available. Otherwise it uses the standard PDF device.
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
#'
#' files <- tempfile(fileext = c(".png", ".pdf"))
#' iso_save(isotib_dim(3, 4), files, width = 3)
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
  if (!is.character(file) || length(file) == 0 || anyNA(file)) {
    cli::cli_abort("{.arg file} must be a character vector of file paths.")
  }
  height <- height %||% (width * iso_asp(x))
  for (f in file) {
    save_one(x, f, width, height, dpi, bg)
  }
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

save_one <- function(x, file, width, height, dpi, bg, call = caller_env()) {
  previous <- grDevices::dev.cur()
  open_device(file, width, height, dpi, bg, call = call)
  on.exit(
    {
      grDevices::dev.off()
      if (previous > 1) grDevices::dev.set(previous)
    },
    add = TRUE
  )
  grid::grid.draw(isotib_grob(x))
}

open_device <- function(file, width, height, dpi, bg, call = caller_env()) {
  ext <- tolower(tools::file_ext(file))
  switch(
    ext,
    png = open_png(file, width, height, dpi, bg),
    pdf = open_pdf(file, width, height, bg),
    svg = open_svg(file, width, height, bg, call = call),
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
  if (!opens_device(cairo_pdf_device(file, width, height, bg))) {
    grDevices::pdf(file, width = width, height = height, bg = bg)
  }
}

# The base SVG device needs Cairo; svglite does not
open_svg <- function(file, width, height, bg, call = caller_env()) {
  if (opens_device(cairo_svg_device(file, width, height, bg))) {
    return(invisible())
  }
  if (!rlang::is_installed("svglite")) {
    cli::cli_abort(
      c(
        "Can't write SVG files because the Cairo graphics library can't be loaded.",
        "i" = "Install the {.pkg svglite} package to write SVG files without it."
      ),
      call = call
    )
  }
  svglite::svglite(file, width = width, height = height, bg = bg)
}

# Thin wrappers so that tests can stand in for a broken Cairo installation
cairo_pdf_device <- function(file, width, height, bg) {
  grDevices::cairo_pdf(file, width = width, height = height, bg = bg)
}

cairo_svg_device <- function(file, width, height, bg) {
  grDevices::svg(file, width = width, height = height, bg = bg)
}

# Did evaluating `code` open a graphics device? `capabilities("cairo")` can be
# `TRUE` when Cairo can't be loaded (e.g. on macOS without XQuartz), in which
# case the Cairo devices warn and open nothing.
opens_device <- function(code) {
  before <- length(grDevices::dev.list())
  suppressWarnings(try(code, silent = TRUE))
  length(grDevices::dev.list()) > before
}
