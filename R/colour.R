#' Colour rows by the values of a column
#'
#' Paints each row according to its value in one column. It does not group or
#' reorder rows. Use it to show the group of each row before [iso_rows()]
#' separates the groups. Use it also to keep the colour of a row through steps
#' that filter or reorder rows.
#'
#' With an unnamed `fill`, `iso_colour()` gives colours to values in sorted
#' order, or in the order of the levels of a factor. Thus a factor keeps the
#' same colours when some of its levels are absent. A named `fill` maps each
#' value to a colour directly. This also keeps colours stable from one table to
#' the next. Rows whose value is `NA` keep their current colours.
#'
#' @param x An isotib.
#' @param by <[`tidy-select`][dplyr::dplyr_tidy_select]> The column whose
#'   values set the colours. Must select exactly one column.
#' @param fill `TRUE` for the default palette. Otherwise, a character vector of
#'   colours, one per distinct value. A character vector named by value also
#'   works, as does a function that takes a number of values and returns that
#'   many colours.
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns to paint.
#'   Defaults to all columns.
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' x <- isotib(mtcars[c(1:3, 5:7, 19:20), 1:5])
#'
#' x |> iso_colour(by = cyl)
#' x |> iso_colour(by = cyl, fill = c("4" = "gold", "6" = "pink", "8" = "skyblue"), cols = cyl)
iso_colour <- function(x, by, fill = TRUE, cols = NULL) {
  check_isotib(x)
  by <- tidyselect::eval_select(enquo(by), x$data)
  if (length(by) != 1) {
    cli::cli_abort(
      c(
        "{.arg by} must select exactly one column.",
        "x" = "It selects {length(by)}."
      )
    )
  }
  colours <- value_colours(x$data[[by]], fill)
  cols <- select_cols(x, enquo(cols))
  painted <- which(!is.na(colours))
  x$fill[painted, cols] <- colours[painted]
  x
}

#' @rdname iso_colour
#' @export
iso_color <- iso_colour

# One colour per element of `values`, NA where the value is NA
value_colours <- function(values, fill, call = caller_env()) {
  keys <- as.character(values)
  if (is.character(fill) && !is.null(names(fill))) {
    check_colours(fill, call = call)
    unmatched <- setdiff(keys[!is.na(keys)], names(fill))
    if (length(unmatched) > 0) {
      cli::cli_abort(
        "{.arg fill} has no colour for {.val {unmatched}}.",
        call = call
      )
    }
    return(unname(fill[keys]))
  }
  levels <- if (is.factor(values)) {
    levels(values)
  } else {
    as.character(sort(unique(values)))
  }
  palette <- resolve_palette(fill, length(levels), row_palette, call = call)
  palette[match(keys, levels)]
}
