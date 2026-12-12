#' Highlight cells
#'
#' Paints the cells at the intersection of `rows` and `cols`. If you leave out
#' either one, the selection includes all rows or all columns. With `where`,
#' `iso_highlight()` paints only the cells in that intersection whose values
#' pass a test. Use this to pick out single cells, such as missing values,
#' across several columns at once.
#'
#' @param x An isotib.
#' @param rows Rows to paint. Give row positions as they appear in the
#'   picture, or an expression that returns a logical vector. The expression
#'   uses the underlying data, as in [dplyr::filter()].
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns to paint.
#' @param fill A single colour, or one colour per selected row. Defaults to
#'   the highlight colour set in [iso_theme()].
#' @param where Optional. A function, or a formula as in [rlang::as_function()],
#'   that applies to each selected column. It must return a logical vector with
#'   one value per row. `iso_highlight()` paints the cells where it returns
#'   `TRUE`.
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
#' x |> iso_highlight(cols = c(mpg, disp), where = ~ .x > 20)
#'
#' df <- data.frame(a = c(1, NA, 3), b = c(NA, "y", "z"))
#' isotib(df) |> iso_highlight(where = is.na, fill = "firebrick")
iso_highlight <- function(
  x,
  rows = NULL,
  cols = NULL,
  fill = NULL,
  where = NULL
) {
  check_isotib(x)
  rows <- select_rows(x, enquo(rows))
  cols <- select_cols(x, enquo(cols))
  fill <- check_colours(fill %||% x$theme$highlight)
  if (!length(fill) %in% c(1L, length(rows))) {
    cli::cli_abort(
      "{.arg fill} must be a single colour or one colour per selected row ({length(rows)})."
    )
  }
  fill <- matrix(fill, nrow = length(rows), ncol = length(cols))
  if (!is.null(where)) {
    keep <- cell_mask(x$data[rows, cols], where)
    fill[!keep] <- x$fill[rows, cols, drop = FALSE][!keep]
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

# Logical matrix with one value per cell of `data`: does the cell pass `where`?
cell_mask <- function(data, where, call = caller_env()) {
  where <- rlang::as_function(where, call = call)
  mask <- lapply(data, function(col) {
    out <- where(col)
    if (!is.logical(out) || length(out) != length(col)) {
      cli::cli_abort(
        "{.arg where} must return a logical vector with one value per row.",
        call = call
      )
    }
    out %in% TRUE
  })
  matrix(unlist(mask), nrow = nrow(data), ncol = ncol(data))
}
