#' Highlight cells
#'
#' Paints the cells at the intersection of `rows` and `cols`. Leaving either
#' one out selects all rows or all columns.
#'
#' @param x An isotib.
#' @param rows Rows to paint. Either row positions in the displayed order, or
#'   an expression evaluated in the underlying data that returns a logical
#'   vector, as in [dplyr::filter()].
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns to paint.
#' @param fill A single colour, or one colour per selected row. Defaults to
#'   the highlight colour set in [iso_theme()].
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' x <- isotib(head(mtcars[, 1:5], 8))
#'
#' x |> iso_highlight(cols = c(mpg, hp))
#' x |> iso_highlight(rows = 2:3, fill = "steelblue")
#' x |> iso_highlight(rows = cyl == 6, cols = cyl)
iso_highlight <- function(x, rows = NULL, cols = NULL, fill = NULL) {
  check_isotib(x)
  rows <- select_rows(x, enquo(rows))
  cols <- select_cols(x, enquo(cols))
  fill <- check_colours(fill %||% x$theme$highlight)
  if (!length(fill) %in% c(1L, length(rows))) {
    cli::cli_abort(
      "{.arg fill} must be a single colour or one colour per selected row ({length(rows)})."
    )
  }
  x$fill[rows, cols] <- fill
  x
}

# Row positions for an optional quosure; all rows if NULL
select_rows <- function(x, rows, call = caller_env()) {
  n <- nrow(x$data)
  if (quo_is_null(rows)) {
    return(seq_len(n))
  }
  value <- eval_tidy(rows, x$data)
  if (is.logical(value) && length(value) == n) {
    return(which(value))
  }
  if (is.numeric(value) && all(value %in% seq_len(n))) {
    return(as.integer(value))
  }
  cli::cli_abort(
    "{.arg rows} must be row positions between 1 and {n}, or a logical vector with one value per row.",
    call = call
  )
}
