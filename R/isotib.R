#' Create an isotib from a data frame
#'
#' An isotib is a specification for an isometric picture of a data frame, in
#' which every cell is a cube. Nothing appears until you print the object, turn
#' it into a grob with [isotib_grob()], or save it with [iso_save()].
#'
#' If `data` is a grouped data frame, its groups become row groups. `isotib()`
#' arranges the rows so that each group is contiguous, and puts a gap between
#' groups. Use [iso_rows()] to change the gap or to colour the groups.
#'
#' @param data A data frame. Typically a small subset of a larger one, e.g.
#'   the result of [dplyr::slice_sample()] and [dplyr::select()].
#'
#' @return An `isotib` object.
#' @export
#'
#' @examples
#' isotib(head(mtcars[, 1:4]))
#'
#' mtcars[c(1:3, 5:7, 19:20), 1:5] |>
#'   dplyr::group_by(cyl) |>
#'   isotib() |>
#'   iso_rows(fill = TRUE) |>
#'   iso_labels()
isotib <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}."
    )
  }
  by <- dplyr::group_vars(data)
  data <- tibble::as_tibble(dplyr::ungroup(data))
  check_dims(nrow(data), ncol(data))

  x <- new_isotib(data)
  if (length(by) > 0) {
    x <- set_row_groups(x, group_ids(data, by), by)
    x$rows$label <- as.character(seq_len(nrow(data)))
  }
  x
}

#' Create an abstract isotib from dimensions
#'
#' Makes an isotib that stands for a generic table with `n_rows` rows and
#' `n_cols` columns. Use it for schematic figures that do not come from real
#' data.
#'
#' @param n_rows,n_cols Number of rows and columns.
#' @param col_names Optional character vector of column names. Defaults to
#'   capital letters.
#'
#' @return An `isotib` object.
#' @export
#'
#' @examples
#' isotib_dim(10, 6) |>
#'   iso_rows(groups = c(3, 4, 3), fill = TRUE, cols = 1) |>
#'   iso_cols(2:4, 5:6) |>
#'   iso_labels()
isotib_dim <- function(n_rows, n_cols, col_names = NULL) {
  check_count(n_rows)
  check_count(n_cols)
  col_names <- col_names %||% default_col_names(n_cols)
  if (!is.character(col_names) || length(col_names) != n_cols) {
    cli::cli_abort(
      "{.arg col_names} must be a character vector of length {n_cols}."
    )
  }
  cols <- rep(list(rep(NA, n_rows)), n_cols)
  names(cols) <- col_names
  isotib(tibble::new_tibble(cols, nrow = as.integer(n_rows)))
}

#' Test whether an object is an isotib
#'
#' @param x An object.
#'
#' @return `TRUE` or `FALSE`.
#' @export
#'
#' @examples
#' is_isotib(isotib_dim(2, 2))
is_isotib <- function(x) {
  inherits(x, "isotib")
}

new_isotib <- function(data, theme = default_theme(), opts = default_opts()) {
  n <- nrow(data)
  p <- ncol(data)
  structure(
    list(
      data = data,
      by = character(),
      rows = tibble::tibble(
        group = rep(0L, n),
        label = as.character(seq_len(n)),
        ghost = rep(FALSE, n)
      ),
      cols = tibble::tibble(
        name = names(data),
        type = unname(vapply(data, vctrs::vec_ptype_abbr, character(1))),
        group = rep(0L, p),
        label = names(data)
      ),
      fill = matrix(theme$fill, nrow = n, ncol = p),
      opts = opts,
      theme = theme
    ),
    class = "isotib"
  )
}

default_opts <- function() {
  list(
    row_gap = 1.5,
    col_gap = 1.5,
    row_labels = FALSE,
    col_labels = FALSE,
    col_types = FALSE
  )
}

# Group ids numbered in the order dplyr sorts group keys
group_ids <- function(data, by) {
  dplyr::group_indices(dplyr::group_by(data, dplyr::across(dplyr::all_of(by))))
}

# Assign row groups and reorder rows so each group is contiguous
set_row_groups <- function(x, ids, by = character()) {
  ord <- order(ids)
  x$data <- x$data[ord, , drop = FALSE]
  x$rows <- x$rows[ord, , drop = FALSE]
  x$rows$group <- as.integer(ids[ord])
  x$fill <- x$fill[ord, , drop = FALSE]
  x$by <- by
  x
}

# Remove a column from the data and the picture
drop_col <- function(x, name, call = caller_env()) {
  j <- match(name, names(x$data))
  if (ncol(x$data) == 1) {
    cli::cli_abort(
      "Can't remove {.field {name}}, the only column, from the picture.",
      call = call
    )
  }
  x$data <- x$data[-j]
  x$cols <- x$cols[-j, , drop = FALSE]
  x$fill <- x$fill[, -j, drop = FALSE]
  x$by <- setdiff(x$by, name)
  x
}

default_col_names <- function(n) {
  if (n <= 26) LETTERS[seq_len(n)] else paste0("V", seq_len(n))
}

check_dims <- function(n, p, call = caller_env()) {
  if (n == 0 || p == 0) {
    cli::cli_abort(
      c(
        "{.arg data} must have at least one row and one column.",
        "x" = "It has {n} row{?s} and {p} column{?s}."
      ),
      call = call
    )
  }
  if (n * p > 2500) {
    cli::cli_warn(
      c(
        "{.arg data} has {n * p} cells, which is a lot of cubes to draw.",
        "i" = "Consider taking a subset of rows and columns first."
      ),
      call = call
    )
  }
}

check_count <- function(x, arg = rlang::caller_arg(x), call = caller_env()) {
  ok <- is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 1 && x == round(x)
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be a single positive whole number.",
      call = call
    )
  }
}

check_isotib <- function(x, arg = rlang::caller_arg(x), call = caller_env()) {
  if (!is_isotib(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be an {.cls isotib}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
}
