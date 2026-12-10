#' Show the result of pivoting longer or wider
#'
#' `iso_pivot_longer()` and `iso_pivot_wider()` reshape an isotib in the same
#' way that [tidyr::pivot_longer()] and [tidyr::pivot_wider()] reshape a data
#' frame. Every value keeps the colour of its source cell. Thus you can follow a
#' value from its place in the wide table to its place in the long table, and
#' back.
#'
#' In `iso_pivot_longer()`, the columns made from column names (`names_to`) are
#' new, and get the highlight colour. With `.names_fill = "source"`, each of
#' their cells takes the colour of the value it labels, so a name and its value
#' match.
#'
#' In `iso_pivot_wider()`, some combinations of values do not occur in the data.
#' The cells for those combinations get `NA`, or `values_fill`, and the
#' `missing` colour set in [iso_theme()]. If `values_fn` computes a value from
#' several rows, its cell gets the highlight colour. Identifying columns take
#' the colours of the first row with each combination of their values.
#'
#' The result keeps the row groups of `x` if their columns are still present
#' after the pivot.
#'
#' @param x An isotib.
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns to pivot
#'   into longer format.
#' @param names_to,values_to Names of the new columns, as in
#'   [tidyr::pivot_longer()].
#' @param id_cols,names_from,values_from Columns that identify each row,
#'   that supply the new column names, and that supply the values, as in
#'   [tidyr::pivot_wider()].
#' @param ... Further arguments passed on to the tidyr function.
#' @param .names_fill `"highlight"` or `"source"`: how to colour the cells of
#'   the `names_to` columns.
#' @param .fill Colour for new columns and computed cells. Defaults to the
#'   highlight colour set in [iso_theme()].
#'
#' @return An isotib.
#' @export
#'
#' @examplesIf rlang::is_installed("tidyr")
#' wide <- data.frame(
#'   country = c("AU", "JP"),
#'   `2016` = c(82.5, 84.1),
#'   `2017` = c(82.6, 84.2),
#'   check.names = FALSE
#' )
#' x <- isotib(wide) |>
#'   iso_highlight(cols = `2016`, fill = "#FFFFBF") |>
#'   iso_highlight(cols = `2017`, fill = "#FFBFFF") |>
#'   iso_labels(rows = FALSE)
#'
#' long <- iso_pivot_longer(x, -country, names_to = "year", values_to = "life_exp")
#' long
#' iso_pivot_wider(long, names_from = year, values_from = life_exp)
iso_pivot_longer <- function(
  x,
  cols,
  ...,
  names_to = "name",
  values_to = "value",
  .names_fill = NULL,
  .fill = NULL
) {
  rlang::check_installed("tidyr")
  check_isotib(x)
  check_colours(.fill)
  .names_fill <- rlang::arg_match0(
    .names_fill %||% "highlight",
    c("highlight", "source"),
    arg_nm = ".names_fill"
  )
  x <- drop_ghosts(x)
  highlight <- .fill %||% x$theme$highlight
  pivoted <- names(tidyselect::eval_select(enquo(cols), x$data))

  data <- x$data
  data[[row_id_col]] <- seq_len(nrow(data))
  dots <- rlang::list2(...)
  # A copy of the data in which each pivoted value is replaced by the name of
  # its column, pivoted the same way, says where each value came from
  tracker <- data
  for (col in pivoted) {
    tracker[[col]] <- rep(col, nrow(data))
    if (isTRUE(dots$values_drop_na)) {
      tracker[[col]][is.na(data[[col]])] <- NA
    }
  }
  pivot <- function(d, args) {
    rlang::inject(tidyr::pivot_longer(
      d,
      cols = dplyr::all_of(pivoted),
      names_to = names_to,
      values_to = values_to,
      !!!args
    ))
  }
  result <- pivot(data, dots)
  traced <- pivot(
    tracker,
    dots[setdiff(names(dots), c("values_transform", "values_ptypes"))]
  )

  from <- result[[row_id_col]]
  result[[row_id_col]] <- NULL
  traced[[row_id_col]] <- NULL
  kept <- setdiff(names(data), c(pivoted, row_id_col))
  name_cols <- setdiff(names_to, ".value")
  value_cols <- setdiff(names(result), c(kept, name_cols))

  out <- inherit_style(new_isotib(result), x)
  out$rows$label <- x$rows$label[from]
  out$rows$group <- x$rows$group[from]
  for (col in kept) {
    j <- match(col, names(result))
    src <- match(col, x$cols$name)
    out$fill[, j] <- x$fill[from, src]
    out$cols$label[j] <- x$cols$label[src]
    out$cols$group[j] <- x$cols$group[src]
  }
  source_fill <- NULL
  for (col in value_cols) {
    src <- match(traced[[col]], x$cols$name)
    fill <- rep(x$theme$missing, nrow(result))
    fill[!is.na(src)] <- x$fill[cbind(from[!is.na(src)], src[!is.na(src)])]
    out$fill[, match(col, names(result))] <- fill
    source_fill <- source_fill %||% fill
  }
  for (col in name_cols) {
    j <- match(col, names(result))
    out$fill[, j] <- if (.names_fill == "source") source_fill else highlight
  }
  keep_groups(out, x)
}

#' @rdname iso_pivot_longer
#' @export
iso_pivot_wider <- function(
  x,
  id_cols = NULL,
  names_from = name,
  values_from = value,
  ...,
  .fill = NULL
) {
  rlang::check_installed("tidyr")
  check_isotib(x)
  check_colours(.fill)
  x <- drop_ghosts(x)
  highlight <- .fill %||% x$theme$highlight
  data <- x$data
  names_from <- names(tidyselect::eval_select(enquo(names_from), data))
  values_from <- names(tidyselect::eval_select(enquo(values_from), data))
  id_cols <- enquo(id_cols)

  dots <- rlang::list2(...)
  # A copy of the data in which each value is replaced by "column:row",
  # pivoted the same way, says where each value came from
  tracker <- data
  for (col in values_from) {
    tracker[[col]] <- paste0(match(col, names(data)), ":", seq_len(nrow(data)))
  }
  pivot <- function(d, args) {
    rlang::inject(tidyr::pivot_wider(
      d,
      id_cols = !!id_cols,
      names_from = dplyr::all_of(names_from),
      values_from = dplyr::all_of(values_from),
      !!!args
    ))
  }
  result <- pivot(data, dots)
  traced <- suppressWarnings(pivot(
    tracker,
    dots[setdiff(names(dots), c("values_fill", "values_fn", "unused_fn"))]
  ))

  id_names <- setdiff(
    intersect(names(result), names(data)),
    c(names_from, values_from)
  )
  first <- vctrs::vec_match(result[id_names], data[id_names])
  out <- inherit_style(new_isotib(result), x)
  out$rows$label <- x$rows$label[first]
  for (col in id_names) {
    j <- match(col, names(result))
    src <- match(col, x$cols$name)
    out$fill[, j] <- x$fill[first, src]
    out$cols$label[j] <- x$cols$label[src]
  }
  for (col in setdiff(names(result), id_names)) {
    out$fill[, match(col, names(result))] <- traced_fill(
      traced[[col]],
      x,
      highlight
    )
  }
  out$rows$group <- rep(0L, nrow(result))
  keep_groups(out, x)
}

# Fill for a column of "column:row" codes from a pivot_wider() tracker
traced_fill <- function(codes, x, highlight) {
  if (is.list(codes)) {
    single <- lengths(codes) == 1
    flat <- rep(NA_character_, length(codes))
    flat[single] <- unlist(codes[single])
    fill <- traced_fill(flat, x, highlight)
    fill[lengths(codes) > 1] <- highlight
    return(fill)
  }
  parts <- strsplit(codes, ":", fixed = TRUE)
  ok <- !is.na(codes)
  fill <- rep(x$theme$missing, length(codes))
  if (any(ok)) {
    loc <- matrix(as.integer(unlist(parts[ok])), ncol = 2, byrow = TRUE)
    fill[ok] <- x$fill[loc[, c(2, 1), drop = FALSE]]
  }
  fill
}

# Keep the row groups of `x` if their columns survive
keep_groups <- function(out, x) {
  if (length(x$by) > 0 && all(x$by %in% names(out$data))) {
    return(set_row_groups(out, group_ids(out$data, x$by), x$by))
  }
  out$rows$group <- rep(0L, nrow(out$data))
  out
}
