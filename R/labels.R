#' Add row and column labels
#'
#' Labels are positioned from the layout, so they follow the cubes when gaps
#' are added. Label size, colour, and font are set with [iso_theme()].
#'
#' @param x An isotib.
#' @param rows,cols `TRUE` to show the default labels (row numbers and column
#'   names), `FALSE` to hide them, or a character vector of labels to use
#'   instead.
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
iso_labels <- function(x, rows = TRUE, cols = TRUE) {
  check_isotib(x)
  x <- set_labels(x, rows, "rows")
  set_labels(x, cols, "cols")
}

set_labels <- function(x, labels, which, call = caller_env()) {
  n <- nrow(x[[which]])
  flag <- paste0(sub("s$", "", which), "_labels")
  if (rlang::is_bool(labels)) {
    x$opts[[flag]] <- labels
    return(x)
  }
  if (!is.character(labels) || length(labels) != n) {
    cli::cli_abort(
      "{.arg {which}} must be {.code TRUE}, {.code FALSE}, or a character vector of length {n}.",
      call = call
    )
  }
  x[[which]]$label <- labels
  x$opts[[flag]] <- TRUE
  x
}
