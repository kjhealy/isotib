#' Set the appearance of an isotib
#'
#' Arguments left as `NULL` keep their current value. Sizes are relative to
#' the side of a cube, so a figure looks the same at any output size.
#'
#' @param x An isotib.
#' @param fill Base colour of cubes. Changing it recolours only the cubes
#'   that still have the previous base colour.
#' @param highlight Default colour for [iso_highlight()], [iso_mutate()],
#'   [iso_summarize()], and [iso_across()].
#' @param outline Colour of cube outlines.
#' @param outline_width Width of cube outlines, as a fraction of a cube side.
#' @param shade Numeric vector of length two: how much to darken the top and
#'   the side face of each cube relative to its front face. Negative values
#'   lighten.
#' @param depth Thickness of the cubes, in cube units.
#' @param label_size Height of label text, as a fraction of a cube side.
#' @param label_colour Colour of label text.
#' @param label_family Font family of label text.
#' @param col_label_style How column labels are placed. `"slanted"` labels
#'   run out from the back edge of each column's top face along the depth
#'   axis. `"flat"` labels are horizontal and end at that edge.
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' isotib_dim(4, 5) |>
#'   iso_labels() |>
#'   iso_theme(fill = "lightblue", depth = 0.5, label_colour = "navy")
iso_theme <- function(
  x,
  fill = NULL,
  highlight = NULL,
  outline = NULL,
  outline_width = NULL,
  shade = NULL,
  depth = NULL,
  label_size = NULL,
  label_colour = NULL,
  label_family = NULL,
  col_label_style = NULL
) {
  check_isotib(x)
  if (!is.null(fill)) {
    check_colours(fill)
    x$fill[x$fill == x$theme$fill] <- fill
  }
  check_colours(highlight)
  check_colours(outline)
  check_colours(label_colour)
  if (!is.null(shade) && !(is.numeric(shade) && length(shade) == 2)) {
    cli::cli_abort("{.arg shade} must be a numeric vector of length 2.")
  }
  check_positive(outline_width)
  check_positive(depth)
  check_positive(label_size)
  if (!is.null(col_label_style)) {
    col_label_style <- rlang::arg_match0(
      col_label_style,
      c("slanted", "flat"),
      arg_nm = "col_label_style"
    )
  }

  new <- list(
    fill = fill,
    highlight = highlight,
    outline = outline,
    outline_width = outline_width,
    shade = shade,
    depth = depth,
    label_size = label_size,
    label_colour = label_colour,
    label_family = label_family,
    col_label_style = col_label_style
  )
  x$theme <- utils::modifyList(x$theme, new[!vapply(new, is.null, logical(1))])
  x
}

default_theme <- function() {
  list(
    fill = "#D9DCE1",
    highlight = "#F28E2B",
    outline = "#22262B",
    outline_width = 0.03,
    shade = c(0.12, 0.3),
    depth = 1,
    label_size = 0.42,
    label_colour = "#22262B",
    label_family = "",
    col_label_style = "slanted"
  )
}

# The two default palettes interleave their hues, so that row groups and
# column groups are not mistaken for one another when both are coloured.
row_palette <- function(n) {
  grDevices::hcl(h = 360 * (seq_len(n) - 1) / n, c = 75, l = 65)
}

col_palette <- function(n) {
  grDevices::hcl(h = 360 * (seq_len(n) - 0.5) / n + 30, c = 30, l = 88)
}

# Turn a `fill` argument into exactly `n` colours
resolve_palette <- function(fill, n, default, call = caller_env()) {
  if (isTRUE(fill)) {
    fill <- default
  }
  if (is.function(fill)) {
    fill <- fill(n)
  }
  if (!is.character(fill)) {
    cli::cli_abort(
      "{.arg fill} must be {.code TRUE}, a character vector of colours, or a function.",
      call = call
    )
  }
  check_colours(fill, call = call)
  if (length(fill) == 1) {
    fill <- rep(fill, n)
  }
  if (length(fill) < n) {
    cli::cli_abort(
      c(
        "{.arg fill} must have at least one colour per group.",
        "x" = "There are {n} group{?s} but {length(fill)} colour{?s}."
      ),
      call = call
    )
  }
  unname(fill[seq_len(n)])
}

check_colours <- function(x, arg = rlang::caller_arg(x), call = caller_env()) {
  if (is.null(x)) {
    return(invisible(x))
  }
  ok <- is.character(x) &&
    !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
  if (!ok) {
    cli::cli_abort("{.arg {arg}} must contain valid colours.", call = call)
  }
  invisible(x)
}

check_positive <- function(x, arg = rlang::caller_arg(x), call = caller_env()) {
  if (is.null(x)) {
    return(invisible(x))
  }
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= 0) {
    cli::cli_abort(
      "{.arg {arg}} must be a single positive number.",
      call = call
    )
  }
  invisible(x)
}
