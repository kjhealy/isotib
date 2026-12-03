#' Show the result of a summarize step
#'
#' Runs [dplyr::summarise()] on the data behind an isotib, by its row groups,
#' and returns an isotib of the result: one row per group, with the grouping
#' columns followed by the new summary columns. Group colours set with
#' [iso_rows()] carry over to the grouping columns, and the summary columns
#' are highlighted.
#'
#' @param x An isotib.
#' @param ... Name-value pairs passed on to [dplyr::summarise()].
#' @param .gap Gap between the rows of the result, in cube units.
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
iso_summarize <- function(x, ..., .gap = 0, .fill = NULL) {
  check_isotib(x)
  check_colours(.fill)
  grouped <- dplyr::group_by(x$data, dplyr::across(dplyr::all_of(x$by)))
  result <- dplyr::summarise(grouped, ..., .groups = "drop")

  out <- inherit_style(isotib(result), x)
  out$rows$group <- seq_len(nrow(result))
  out$opts$row_gap <- check_gap(.gap)

  keys <- names(result) %in% x$by
  if (!is.null(x$row_palette) && length(x$row_palette) == nrow(result)) {
    out$fill[, keys] <- x$row_palette
    out$row_palette <- x$row_palette
  }
  out$fill[, !keys] <- .fill %||% x$theme$highlight
  out
}

#' @rdname iso_summarize
#' @export
iso_summarise <- iso_summarize

#' Show the result of a mutate step
#'
#' Runs [dplyr::mutate()] on the data behind an isotib, by its row groups,
#' and returns an isotib of the result. Columns that are new or whose values
#' changed are highlighted; everything else keeps its appearance.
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
  out$row_palette <- x$row_palette
  out$fill[, kept] <- x$fill[, from[kept]]
  out$cols$group[kept] <- x$cols$group[from[kept]]
  out$cols$label[kept] <- x$cols$label[from[kept]]
  if (any(x$cols$group > 0)) {
    out$cols$group[!kept] <- max(x$cols$group) + 1L
  }
  out$fill[, changed] <- .fill %||% x$theme$highlight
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
