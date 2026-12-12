#' Show the result of a summarize step
#'
#' Runs [dplyr::summarise()] on the data behind an isotib, by its row groups.
#' The result is an isotib with one row per group: the grouping columns, then
#' the new summary columns. The grouping columns keep the colours they had in
#' the first row of each group. The summary columns get the highlight colour.
#'
#' As in dplyr, the result is by default still grouped by all but the last
#' grouping variable. Thus a chain of summarize steps removes one grouping
#' variable at a time. The same gap as in the input separates the groups that
#' remain.
#'
#' @param x An isotib.
#' @param ... Name-value pairs passed on to [dplyr::summarise()].
#' @param .groups Grouping of the result. `"drop_last"` (the default) drops the
#'   last grouping variable. `"drop"` drops all of them. `"keep"` keeps all of
#'   them, which puts every row of the result in a group of its own.
#' @param .gap Gap between the groups of the result, in cube units. Defaults
#'   to the gap between row groups in `x`.
#' @param .fill Colour for the summary columns. Defaults to the highlight
#'   colour set in [iso_theme()].
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' x <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
#'   isotib() |>
#'   iso_rows(by = cyl, fill = TRUE, cols = cyl)
#'
#' iso_summarize(x, mpg = mean(mpg), n = dplyr::n())
#'
#' # Each summarize step drops the last grouping variable
#' y <- mtcars[, c("cyl", "am", "gear")] |>
#'   isotib() |>
#'   iso_rows(by = c(cyl, am, gear), gap = 0.5) |>
#'   iso_colour(by = cyl)
#'
#' y |>
#'   iso_summarize(n = dplyr::n()) |>
#'   iso_summarize(n = sum(n))
iso_summarize <- function(x, ..., .groups = NULL, .gap = NULL, .fill = NULL) {
  check_isotib(x)
  check_colours(.fill)
  .groups <- rlang::arg_match0(
    .groups %||% "drop_last",
    c("drop_last", "drop", "keep"),
    arg_nm = ".groups"
  )
  x <- drop_ghosts(x)
  grouped <- dplyr::group_by(x$data, dplyr::across(dplyr::all_of(x$by)))
  result <- dplyr::summarise(grouped, ..., .groups = .groups)
  by <- dplyr::group_vars(result)
  result <- dplyr::ungroup(result)

  out <- inherit_style(isotib(result), x)
  if (length(by) > 0) {
    out <- set_row_groups(out, group_ids(result, by), by)
  }
  if (!is.null(.gap)) {
    out$opts$row_gap <- check_gap(.gap)
  }

  keys <- names(result) %in% x$by
  if (any(keys)) {
    key_names <- names(result)[keys]
    first <- vctrs::vec_match(result[key_names], x$data[key_names])
    out$fill[, keys] <- x$fill[first, match(key_names, x$cols$name)]
  }
  out$fill[, !keys] <- .fill %||% x$theme$highlight
  out
}

iso_summarise <- iso_summarize

#' Show the result of a mutate step
#'
#' Runs [dplyr::mutate()] on the data behind an isotib, by its row groups, and
#' returns an isotib of the result. Columns that are new or whose values changed
#' get the highlight colour. All other cells keep their appearance.
#'
#' @param x An isotib.
#' @param ... Name-value pairs passed on to [dplyr::mutate()].
#' @param .fill Colour for new and changed columns. Defaults to the highlight
#'   colour set in [iso_theme()].
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' x <- isotib(head(mtcars[, c("cyl", "mpg", "hp")]))
#'
#' iso_mutate(x, ratio = hp / mpg)
#' iso_mutate(x, dplyr::across(c(mpg, hp), round))
iso_mutate <- function(x, ..., .fill = NULL) {
  check_isotib(x)
  check_colours(.fill)
  x <- drop_ghosts(x)
  grouped <- dplyr::group_by(x$data, dplyr::across(dplyr::all_of(x$by)))
  result <- dplyr::ungroup(dplyr::mutate(grouped, ...))

  from <- match(names(result), x$cols$name)
  kept <- !is.na(from)
  changed <- !kept
  changed[kept] <- !mapply(
    identical,
    as.list(result)[kept],
    as.list(x$data)[from[kept]]
  )

  out <- inherit_style(new_isotib(result), x)
  out$by <- intersect(x$by, names(result))
  out$rows <- x$rows
  out$fill[, kept] <- x$fill[, from[kept]]
  out$cols$group[kept] <- x$cols$group[from[kept]]
  out$cols$label[kept] <- x$cols$label[from[kept]]
  if (any(x$cols$group > 0)) {
    out$cols$group[!kept] <- max(x$cols$group) + 1L
  }
  out$fill[, changed] <- .fill %||% x$theme$highlight
  out$data <- forget_inner_fill(out$data, changed)
  out
}

#' Show the columns an across() call works on
#'
#' Highlights whole columns, as a picture of [dplyr::across()] or of mapping
#' a function over columns.
#'
#' @param x An isotib.
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns to
#'   highlight.
#' @param fill Colour for the selected columns. Defaults to the highlight
#'   colour set in [iso_theme()].
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' isotib(head(iris)) |>
#'   iso_across(where(is.numeric))
iso_across <- function(x, cols, fill = NULL) {
  iso_highlight(x, cols = {{ cols }}, fill = fill)
}

# Carry theme, gaps, and label visibility from one isotib to a derived one
inherit_style <- function(out, x) {
  out$fill[] <- x$theme$fill
  out$theme <- x$theme
  out$opts <- x$opts
  out
}
