#' Show the result of binding tables by rows or by columns
#'
#' `iso_bind_rows()` stacks isotibs in the same way that [dplyr::bind_rows()]
#' stacks data frames. `iso_bind_cols()` puts isotibs side by side, as
#' [dplyr::bind_cols()] does. Every cell of the result keeps the colour it had
#' in its source table, so the pieces stay distinct.
#'
#' `iso_bind_rows()` matches columns by name. If a table does not have a column
#' that another table has, its rows get `NA` in that column. Those cells get the
#' `missing` colour set in [iso_theme()]. A column that `.id` makes is new, and
#' gets the highlight colour.
#'
#' The result takes its theme and options from the first isotib.
#'
#' @param ... Isotibs to bind, or a single list of them. For `iso_bind_rows()`,
#'   the names become the values of the `.id` column.
#' @param .id Name of a new column that records which input each row came
#'   from, as in [dplyr::bind_rows()]. `NULL` for none.
#' @param .fill Colour for the `.id` column. Defaults to the highlight colour
#'   set in [iso_theme()].
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' a <- isotib(data.frame(x = 1:3, y = c("a", "b", "c"))) |>
#'   iso_highlight(fill = "#FFFFBF")
#' b <- isotib(data.frame(x = 4:5, z = c(TRUE, FALSE))) |>
#'   iso_highlight(fill = "#FFBFFF")
#'
#' iso_bind_rows(first = a, second = b, .id = "source") |>
#'   iso_labels(rows = FALSE)
#'
#' iso_bind_cols(a, isotib(data.frame(w = c(0.1, 0.2, 0.3))))
iso_bind_rows <- function(..., .id = NULL, .fill = NULL) {
  inputs <- bind_inputs(...)
  check_colours(.fill)
  datas <- lapply(inputs, `[[`, "data")
  result <- dplyr::bind_rows(datas, .id = .id)

  sizes <- vapply(datas, nrow, integer(1))
  from <- rep(seq_along(inputs), sizes)
  rows <- matrix(NA_integer_, nrow = nrow(result), ncol = length(inputs))
  rows[cbind(seq_len(nrow(result)), from)] <- sequence(sizes)
  cols <- do.call(rbind, lapply(inputs, col_positions, names(result)))

  theme <- inputs[[1]]$theme
  assemble(
    result,
    inputs,
    rows,
    cols,
    highlight = .fill %||% theme$highlight,
    missing = theme$missing
  )
}

#' @rdname iso_bind_rows
#' @export
iso_bind_cols <- function(...) {
  inputs <- bind_inputs(...)
  datas <- lapply(inputs, `[[`, "data")
  sizes <- vapply(datas, nrow, integer(1))
  if (length(unique(sizes)) > 1) {
    cli::cli_abort(
      c(
        "All isotibs must have the same number of rows.",
        "x" = "They have {sizes} rows."
      )
    )
  }
  result <- dplyr::bind_cols(datas, .name_repair = "unique_quiet")

  widths <- vapply(datas, ncol, integer(1))
  owner <- rep(seq_along(inputs), widths)
  cols <- matrix(NA_integer_, nrow = length(inputs), ncol = ncol(result))
  cols[cbind(owner, seq_len(ncol(result)))] <- sequence(widths)
  rows <- matrix(seq_len(nrow(result)), nrow(result), length(inputs))

  first <- inputs[[1]]
  out <- assemble(result, inputs, rows, cols, first$theme$highlight, NA)
  out$cols$group <- owner_groups(inputs, owner)
  if (all(first$by %in% names(result))) {
    out$rows <- first$rows
    out$by <- first$by
  }
  out
}

# Inputs given as dots or as a single list
bind_inputs <- function(..., call = caller_env()) {
  inputs <- rlang::list2(...)
  if (length(inputs) == 1 && !is_isotib(inputs[[1]]) && is.list(inputs[[1]])) {
    inputs <- inputs[[1]]
  }
  check_isotibs(inputs, call = call)
}

# Column groups of side-by-side inputs, numbered so that groups from
# different inputs stay distinct
owner_groups <- function(inputs, owner) {
  groups <- lapply(inputs, function(x) x$cols$group)
  offset <- cumsum(c(0L, vapply(groups, max, integer(1))[-length(groups)]))
  unlist(Map(function(g, o) ifelse(g > 0, g + o, 0L), groups, offset))
}
