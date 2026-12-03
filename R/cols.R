#' Group, separate, and colour columns
#'
#' Splits the columns of an isotib into groups and controls how the groups
#' are told apart: by a gap between them, by colour, or both. Columns are
#' never reordered; a gap appears wherever two neighbouring columns belong to
#' different groups.
#'
#' With no selections and no `by`, the existing column groups are kept, so
#' that `gap` and `fill` can be adjusted on their own.
#'
#' @param x An isotib.
#' @param ... <[`tidy-select`][dplyr::dplyr_tidy_select]> One selection per
#'   group, e.g. `where(is.numeric)` or `c(sex, degree)`. Columns not selected
#'   form a remainder group that `fill` does not touch.
#' @param by Use `"type"` to group columns by their type instead of by
#'   selections.
#' @param gap Gap between column groups, in cube units. `0` removes the gap.
#' @param fill Colours for the groups. `TRUE` uses a default palette.
#'   Otherwise a character vector with one colour per group, or a function
#'   that takes a number of groups and returns that many colours.
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' x <- isotib(head(iris))
#'
#' x |> iso_cols(where(is.numeric))
#' x |> iso_cols(starts_with("Sepal"), starts_with("Petal"), fill = TRUE)
#' x |> iso_cols(by = "type", fill = TRUE, gap = 1)
iso_cols <- function(x, ..., by = NULL, gap = NULL, fill = NULL) {
  check_isotib(x)
  selections <- enquos(...)
  if (length(selections) > 0 && !is.null(by)) {
    cli::cli_abort(
      "Supply either selections in {.arg ...} or {.arg by}, not both."
    )
  }

  if (length(selections) > 0) {
    x$cols$group <- selection_groups(x, selections)
  } else if (!is.null(by)) {
    rlang::arg_match0(by, "type")
    x$cols$group <- match(x$cols$type, unique(x$cols$type))
  }

  if (!is.null(gap)) {
    x$opts$col_gap <- check_gap(gap)
  }
  if (!is.null(fill)) {
    x <- fill_col_groups(x, fill)
  }
  x
}

fill_col_groups <- function(x, fill, call = caller_env()) {
  grouped <- x$cols$group > 0
  if (!any(grouped)) {
    cli::cli_abort(
      c(
        "Can't use {.arg fill} when there are no column groups.",
        "i" = "Select columns in {.arg ...} or use {.code by = \"type\"}."
      ),
      call = call
    )
  }
  ids <- match(x$cols$group, sort(unique(x$cols$group[grouped])))
  palette <- resolve_palette(
    fill,
    max(ids, na.rm = TRUE),
    col_palette,
    call = call
  )
  for (j in which(grouped)) {
    x$fill[, j] <- palette[ids[j]]
  }
  x
}

# One group id per column; 0 for columns that no selection picked up
selection_groups <- function(x, selections, call = caller_env()) {
  group <- rep(0L, ncol(x$data))
  for (i in seq_along(selections)) {
    group[tidyselect::eval_select(
      selections[[i]],
      x$data,
      error_call = call
    )] <- i
  }
  group
}

# Column positions for an optional tidyselect quosure; all columns if NULL
select_cols <- function(x, cols, call = caller_env()) {
  if (quo_is_null(cols)) {
    return(seq_len(ncol(x$data)))
  }
  unname(tidyselect::eval_select(cols, x$data, error_call = call))
}
