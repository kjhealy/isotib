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
#' @param missing Colour for cells that a bind, join, or pivot fills with
#'   `NA` because no input supplied a value, as in [iso_bind_rows()],
#'   [iso_join()], and [iso_pivot_wider()].
#' @param outline Colour of cube outlines.
#' @param outline_width Width of cube outlines, as a fraction of a cube side.
#' @param shade Numeric vector of length two: how much to darken the top and
#'   the side face of each cube relative to its front face. Negative values
#'   lighten.
#' @param depth Thickness of the cubes, in cube units.
#' @param label_size Height of label text, as a fraction of a cube side.
#' @param label_colour Colour of label text.
#' @param label_family Font family of label text.
#' @param ghost How far ghost rows, left by [iso_step()] with
#'   `.dropped = "ghost"`, are faded towards white: a number between 0 (not
#'   at all) and 1 (completely).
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
  missing = NULL,
  outline = NULL,
  outline_width = NULL,
  shade = NULL,
  depth = NULL,
  label_size = NULL,
  label_colour = NULL,
  label_family = NULL,
  ghost = NULL,
  col_label_style = NULL
) {
  check_isotib(x)
  new <- compact(list(
    fill = fill,
    highlight = highlight,
    missing = missing,
    outline = outline,
    outline_width = outline_width,
    shade = shade,
    depth = depth,
    label_size = label_size,
    label_colour = label_colour,
    label_family = label_family,
    ghost = ghost,
    col_label_style = col_label_style
  ))
  new <- check_theme(new)
  if (!is.null(new$fill)) {
    x$fill[x$fill == x$theme$fill] <- new$fill
  }
  x$theme <- utils::modifyList(x$theme, new)
  x
}

#' Set default appearance for new isotibs
#'
#' Sets theme values that every isotib created afterwards in the session
#' starts with, so that a set of figures can share one look without calling
#' [iso_theme()] on each. Values not given take the package defaults.
#' [iso_theme()] still overrides them for a single isotib.
#'
#' Each call replaces the previous defaults; it does not add to them. Call
#' it with no arguments to go back to the package defaults.
#'
#' @param ... Named theme values, as in [iso_theme()].
#'
#' @return The previous defaults, invisibly, as a list that can be spliced
#'   back in with `iso_theme_set(!!!old)`.
#' @export
#'
#' @examples
#' old <- iso_theme_set(fill = "lightyellow", depth = 0.4)
#' isotib_dim(3, 4)
#' iso_theme_set(!!!old)
iso_theme_set <- function(...) {
  new <- rlang::list2(...)
  unknown <- setdiff(rlang::names2(new), names(base_theme()))
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "All arguments must be named theme settings.",
        "x" = "Unknown or unnamed: {.val {unknown}}."
      )
    )
  }
  new <- check_theme(compact(new))
  old <- getOption("isotib.theme", list())
  options(isotib.theme = new)
  invisible(old)
}

default_theme <- function() {
  utils::modifyList(base_theme(), getOption("isotib.theme", list()))
}

base_theme <- function() {
  list(
    fill = "#D9DCE1",
    highlight = "#F28E2B",
    missing = "#F2A0A0",
    outline = "#22262B",
    outline_width = 0.03,
    shade = c(0.12, 0.3),
    depth = 1,
    label_size = 0.42,
    label_colour = "#22262B",
    label_family = "",
    ghost = 0.8,
    col_label_style = "slanted"
  )
}

# Check a named list of theme values, returning it unchanged
check_theme <- function(theme, call = caller_env()) {
  check_colours(theme$fill, arg = "fill", call = call)
  check_colours(theme$highlight, arg = "highlight", call = call)
  check_colours(theme$missing, arg = "missing", call = call)
  check_colours(theme$outline, arg = "outline", call = call)
  check_colours(theme$label_colour, arg = "label_colour", call = call)
  shade <- theme$shade
  if (!is.null(shade) && !(is.numeric(shade) && length(shade) == 2)) {
    cli::cli_abort(
      "{.arg shade} must be a numeric vector of length 2.",
      call = call
    )
  }
  check_positive(theme$outline_width, arg = "outline_width", call = call)
  check_positive(theme$depth, arg = "depth", call = call)
  check_positive(theme$label_size, arg = "label_size", call = call)
  if (!is.null(theme$label_family) && !rlang::is_string(theme$label_family)) {
    cli::cli_abort("{.arg label_family} must be a single string.", call = call)
  }
  ghost <- theme$ghost
  ok_ghost <- is.numeric(ghost) &&
    length(ghost) == 1 &&
    !is.na(ghost) &&
    ghost >= 0 &&
    ghost <= 1
  if (!is.null(ghost) && !ok_ghost) {
    cli::cli_abort(
      "{.arg ghost} must be a single number between 0 and 1.",
      call = call
    )
  }
  if (!is.null(theme$col_label_style)) {
    theme$col_label_style <- rlang::arg_match0(
      theme$col_label_style,
      c("slanted", "flat"),
      arg_nm = "col_label_style",
      error_call = call
    )
  }
  theme
}

compact <- function(x) {
  x[!vapply(x, is.null, logical(1))]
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
