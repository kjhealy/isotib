#' Add row and column labels
#'
#' `iso_labels()` places labels from the layout, so they follow the cubes when
#' gaps change. Set label size, colour, and font with [iso_theme()].
#'
#' `iso_labels()` evaluates `rows` in the underlying data, so `rows` can name a
#' column whose values become the row labels. A bare column name, such as `rows
#' = id`, also removes that column from the picture. The column identifies rows
#' and does not appear as cubes. To label rows from a column and keep the column
#' in the picture, use an expression such as `rows = as.character(id)`.
#'
#' @param x An isotib.
#' @param rows `TRUE` to show the default labels (row numbers), `FALSE` to
#'   hide them, a vector with one label per row, or a column of the
#'   underlying data.
#' @param cols `TRUE` to show the default labels (column names), `FALSE` to
#'   hide them, or a vector with one label per column.
#' @param types If `TRUE`, each column label shows the type of the column after
#'   its name, as tibble prints it: `year <int>`. `iso_labels()` gets the types
#'   when it draws the figure. Thus a column that [iso_mutate()] or
#'   [iso_summarize()] makes shows its own type. `NULL` keeps the current
#'   setting.
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' x <- isotib(head(mtcars[, 1:4]))
#'
#' x |> iso_labels()
#' x |> iso_labels(rows = FALSE)
#' x |> iso_labels(rows = letters[1:6], cols = c("A", "B", "C", "D"))
#' x |> iso_labels(types = TRUE)
#'
#' df <- data.frame(id = c(3, 8, 4), x = 1:3, y = c("a", "b", "c"))
#' isotib(df) |> iso_labels(rows = id)
iso_labels <- function(x, rows = TRUE, cols = TRUE, types = NULL) {
  check_isotib(x)
  rows <- enquo(rows)
  if (is_column_symbol(rows, x$data)) {
    name <- rlang::as_name(rows)
    labels <- x$data[[name]]
    x <- drop_col(x, name)
  } else {
    labels <- eval_tidy(rows, x$data)
  }
  x <- set_labels(x, labels, "rows")
  x <- set_labels(x, cols, "cols")
  if (!is.null(types)) {
    if (!rlang::is_bool(types)) {
      cli::cli_abort(
        "{.arg types} must be {.code TRUE}, {.code FALSE}, or {.code NULL}."
      )
    }
    x$opts$col_types <- types
  }
  x
}

set_labels <- function(x, labels, which, call = caller_env()) {
  n <- nrow(x[[which]])
  flag <- paste0(sub("s$", "", which), "_labels")
  if (rlang::is_bool(labels)) {
    x$opts[[flag]] <- labels
    return(x)
  }
  if (!is_label_vector(labels) || length(labels) != n) {
    cli::cli_abort(
      "{.arg {which}} must be {.code TRUE}, {.code FALSE}, or a vector of length {n}.",
      call = call
    )
  }
  x[[which]]$label <- as.character(labels)
  x$opts[[flag]] <- TRUE
  x
}

is_label_vector <- function(x) {
  is.character(x) || is.numeric(x) || is.factor(x)
}

is_column_symbol <- function(quo, data) {
  rlang::quo_is_symbol(quo) && rlang::as_name(quo) %in% names(data)
}

# Column labels as drawn, with types appended if asked for
col_label_strings <- function(x) {
  if (!isTRUE(x$opts$col_types)) {
    return(x$cols$label)
  }
  paste0(x$cols$label, " <", x$cols$type, ">")
}
