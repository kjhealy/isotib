#' Show the result of nesting or unnesting
#'
#' `iso_nest()` packs rows into a list-column of tables, as [tidyr::nest()]
#' does. `iso_unnest()` unpacks a list-column back into rows, as
#' [tidyr::unnest()] does. Both need tidyr.
#'
#' A cell of a list-column is drawn as a pale cube. If the cell holds a data
#' frame, a small grid on the front of the cube shows its rows and columns.
#' A table with more than six rows or four columns shows the first ones, and
#' three dots stand for the rest. If the cell holds something else, such
#' as a vector or a model, a diamond marks the cube. An empty (`NULL`) cell
#' stays empty.
#'
#' Every value keeps the colour of its source cell. After `iso_nest()`, each
#' square of the small grid has the colour of the cell it came from. The key
#' columns take the colours of the first row in each group. After
#' `iso_unnest()`, the values from the inner tables get their colours back.
#' Rows that `keep_empty = TRUE` adds get the `missing` colour set in
#' [iso_theme()].
#'
#' @param x An isotib.
#' @param ... For `iso_nest()`, the columns to nest, as name-variable pairs
#'   of the form `new_col = c(col1, col2)`, as in [tidyr::nest()]. For
#'   `iso_unnest()`, further arguments passed on to [tidyr::unnest()], such
#'   as `keep_empty` or `names_sep`.
#' @param .by <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns to nest
#'   by. All other columns go into the nested tables. If you give neither
#'   `...` nor `.by`, `iso_nest()` nests by the row groups set with
#'   [iso_rows()].
#' @param .key,.names_sep Passed on to [tidyr::nest()].
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> List-columns to
#'   unnest.
#'
#' @return An isotib.
#' @export
#'
#' @examplesIf rlang::is_installed("tidyr")
#' df <- data.frame(
#'   country = rep(c("AU", "JP", "NZ"), each = 3),
#'   year = rep(2015:2017, 3),
#'   life_exp = c(82.4, 82.5, 82.6, 83.8, 84.0, 84.2, 81.4, 81.6, 81.8)
#' )
#' x <- isotib(df) |>
#'   iso_colour(by = country) |>
#'   iso_labels(rows = FALSE)
#'
#' nested <- iso_nest(x, .by = country)
#' iso_compose(
#'   x,
#'   nested,
#'   iso_unnest(nested, data),
#'   labels = c("nest(.by = country)", "unnest(data)")
#' )
iso_nest <- function(x, ..., .by = NULL, .key = NULL, .names_sep = NULL) {
  rlang::check_installed("tidyr")
  check_isotib(x)
  x <- drop_ghosts(x)
  by <- enquo(.by)
  if (rlang::quo_is_null(by) && ...length() == 0 && length(x$by) > 0) {
    by <- rlang::quo(dplyr::all_of(!!x$by))
  }
  result <- rlang::inject(tidyr::nest(
    x$data,
    ...,
    .by = !!by,
    .key = .key,
    .names_sep = .names_sep
  ))

  keys <- intersect(names(result), names(x$data))
  keys <- keys[
    !vapply(
      keys,
      function(col) is.list(result[[col]]) && !is.list(x$data[[col]]),
      logical(1)
    )
  ]
  nested <- setdiff(names(result), keys)
  groups <- if (length(keys) == 0) {
    list(seq_len(nrow(x$data)))
  } else {
    loc <- vctrs::vec_group_loc(x$data[keys])
    loc$loc[vctrs::vec_match(result[keys], loc$key)]
  }

  for (col in nested) {
    result[[col]] <- Map(
      function(inner, rows) {
        src <- match(
          inner_source_names(names(inner), col, .names_sep),
          x$cols$name
        )
        set_inner_fill(inner, x$fill[rows, src, drop = FALSE])
      },
      result[[col]],
      groups
    )
  }

  out <- inherit_style(new_isotib(result), x)
  first <- vapply(groups, `[`, integer(1), 1)
  for (col in keys) {
    j <- match(col, names(result))
    src <- match(col, x$cols$name)
    out$fill[, j] <- x$fill[first, src]
    out$cols$label[j] <- x$cols$label[src]
  }
  out
}

#' @rdname iso_nest
#' @export
iso_unnest <- function(x, cols, ...) {
  rlang::check_installed("tidyr")
  check_isotib(x)
  x <- drop_ghosts(x)
  cols <- names(tidyselect::eval_select(enquo(cols), x$data))
  names_sep <- rlang::list2(...)[["names_sep"]]

  # Number the outer rows, and the rows inside each cell, so that each
  # result row can be traced to its source
  data <- x$data
  data[[row_id_col]] <- seq_len(nrow(data))
  ids <- paste0(".isotib_inner_", cols)
  for (k in seq_along(cols)) {
    data[[cols[k]]] <- lapply(data[[cols[k]]], number_rows, cols[k], ids[k])
  }
  result <- tidyr::unnest(data, cols = dplyr::all_of(cols), ...)

  outer <- result[[row_id_col]]
  result[[row_id_col]] <- NULL
  id_names <- inner_result_names(ids, cols, names_sep)
  inner_rows <- lapply(id_names, function(id) result[[id]])
  result[id_names] <- NULL

  out <- inherit_style(new_isotib(result), x)
  out$rows$label <- x$rows$label[outer]
  for (j in seq_along(result)) {
    col <- names(result)[j]
    src <- match(col, x$cols$name)
    if (!is.na(src) && !col %in% cols) {
      out$fill[, j] <- x$fill[outer, src]
      out$cols$label[j] <- x$cols$label[src]
      out$cols$group[j] <- x$cols$group[src]
    }
  }
  for (k in seq_along(cols)) {
    out <- unnested_fill(out, x, cols[k], outer, inner_rows[[k]], names_sep)
  }
  keep_groups(out, x)
}

# Colour the result columns that came out of list-column `col`
unnested_fill <- function(out, x, col, outer, inner, names_sep) {
  src <- match(col, x$cols$name)
  cells <- x$data[[col]]
  for (j in seq_along(out$data)) {
    if (!came_from(names(out$data)[j], cells, col, names_sep)) {
      next
    }
    name <- inner_source_names(names(out$data)[j], col, names_sep)
    fill <- rep(x$theme$missing, length(outer))
    for (r in which(!is.na(inner))) {
      cell <- cells[[outer[r]]]
      base <- x$fill[outer[r], src]
      if (!is.data.frame(cell)) {
        fill[r] <- base
        next
      }
      k <- match(name, names(cell))
      if (!is.na(k)) {
        fill[r] <- inner_fill(cell, base)[inner[r], k]
      }
    }
    out$fill[, j] <- fill
  }
  out
}

# Does result column `name` come out of list-column `col`?
came_from <- function(name, cells, col, names_sep) {
  inner <- inner_source_names(name, col, names_sep)
  any(vapply(
    cells,
    function(cell) {
      if (is.data.frame(cell)) inner %in% names(cell) else inner == col
    },
    logical(1)
  ))
}

# Give each cell's rows a number in column `id`. Vectors become one-column
# tables so that they can be numbered too.
number_rows <- function(cell, col, id) {
  if (is.null(cell)) {
    return(NULL)
  }
  if (!is.data.frame(cell)) {
    cell <- tibble::tibble(cell = cell, .name_repair = "minimal")
    names(cell) <- col
  }
  cell[[id]] <- seq_len(nrow(cell))
  cell
}

# Names of columns inside a nested table, as they were in the outer table
inner_source_names <- function(names, col, names_sep) {
  if (is.null(names_sep)) {
    return(names)
  }
  prefix <- paste0(col, names_sep)
  ifelse(startsWith(names, prefix), substring(names, nchar(prefix) + 1), names)
}

# Names that inner columns get in the unnested result
inner_result_names <- function(names, cols, names_sep) {
  if (is.null(names_sep)) {
    return(names)
  }
  paste0(cols, names_sep, names)
}

# The colours of an inner table's cells are kept as an attribute, so that
# they travel with the table when its row is moved, filtered, or sliced
inner_fill_attr <- "isotib_fill"

set_inner_fill <- function(inner, fill) {
  attr(inner, inner_fill_attr) <- unname(fill)
  inner
}

# The colours of an inner table's cells: as recorded when it was nested, or
# all `base` if there is no record or it no longer fits the table
inner_fill <- function(inner, base) {
  fill <- attr(inner, inner_fill_attr, exact = TRUE)
  if (is.matrix(fill) && identical(dim(fill), dim(inner))) {
    return(fill)
  }
  matrix(base, nrow(inner), ncol(inner))
}

# Forget the recorded colours of inner tables in list-columns that a step
# changed. Their contents may no longer match the record.
forget_inner_fill <- function(data, changed) {
  for (j in which(changed & is_list_col(data))) {
    data[[j]] <- lapply(data[[j]], function(cell) {
      if (is.data.frame(cell)) {
        attr(cell, inner_fill_attr) <- NULL
      }
      cell
    })
  }
  data
}
