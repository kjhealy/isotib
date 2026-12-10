#' Group, separate, and colour rows
#'
#' Splits the rows of an isotib into groups and controls how the groups are
#' told apart: by a gap between them, by colour, or both. Rows are reordered
#' so that each group is contiguous.
#'
#' Supply at most one of `by` and `groups`. With neither, the existing row
#' groups are kept, so that `gap` and `fill` can be adjusted on their own.
#'
#' @param x An isotib.
#' @param by <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns of the
#'   underlying data to group rows by.
#' @param groups Alternatively, an integer vector of group sizes that sums to
#'   the number of rows, or a vector with one group identifier per row.
#' @param gap Gap between row groups, in cube units. `0` removes the gap.
#' @param fill Colours for the groups. `TRUE` uses a default palette.
#'   Otherwise a character vector with one colour per group, or a function
#'   that takes a number of groups and returns that many colours.
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns that
#'   `fill` applies to. Defaults to all columns.
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' x <- isotib(mtcars[c(1:3, 5:7, 19:20), 1:5])
#'
#' x |> iso_rows(by = cyl)
#' x |> iso_rows(by = cyl, fill = TRUE, cols = cyl)
#' x |> iso_rows(groups = c(2, 6), gap = 1)
iso_rows <- function(
  x,
  by = NULL,
  groups = NULL,
  gap = NULL,
  fill = NULL,
  cols = NULL
) {
  check_isotib(x)
  by <- enquo(by)
  cols <- enquo(cols)
  if (!quo_is_null(by) && !is.null(groups)) {
    cli::cli_abort("Supply only one of {.arg by} and {.arg groups}.")
  }

  if (!quo_is_null(by) || !is.null(groups)) {
    x <- drop_ghosts(x)
  }
  if (!quo_is_null(by)) {
    by <- names(tidyselect::eval_select(by, x$data))
    x <- set_row_groups(x, group_ids(x$data, by), by)
  } else if (!is.null(groups)) {
    x <- set_row_groups(x, row_group_ids(groups, nrow(x$data)))
  }

  if (!is.null(gap)) {
    x$opts$row_gap <- check_gap(gap)
  }
  if (!is.null(fill)) {
    x <- fill_row_groups(x, fill, select_cols(x, cols))
  }
  x
}

fill_row_groups <- function(x, fill, cols, call = caller_env()) {
  ids <- match(x$rows$group, unique(x$rows$group))
  palette <- resolve_palette(fill, max(ids), row_palette, call = call)
  x$fill[, cols] <- palette[ids]
  x
}

# Turn a `groups` specification into one integer id per row
row_group_ids <- function(groups, n, call = caller_env()) {
  if (is.numeric(groups) && length(groups) != n && sum(groups) == n) {
    return(rep(seq_along(groups), times = groups))
  }
  if (length(groups) != n) {
    cli::cli_abort(
      c(
        "{.arg groups} must be group sizes that sum to {n}, or have one value per row.",
        "x" = "It has length {length(groups)} and sum {if (is.numeric(groups)) sum(groups) else NA}."
      ),
      call = call
    )
  }
  match(groups, unique(groups))
}

check_gap <- function(gap, arg = rlang::caller_arg(gap), call = caller_env()) {
  if (!is.numeric(gap) || length(gap) != 1 || is.na(gap) || gap < 0) {
    cli::cli_abort(
      "{.arg {arg}} must be a single non-negative number.",
      call = call
    )
  }
  gap
}
