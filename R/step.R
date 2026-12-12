#' Show the result of any step that keeps track of rows
#'
#' Applies a function to the data behind an isotib. The function must take a
#' data frame and return a data frame, as [dplyr::filter()] and
#' [dplyr::arrange()] do. The result is an isotib in which every row keeps its
#' appearance. Rows that stay after the step keep their colours and labels in
#' their new positions. Thus you can follow a row through a sequence of steps.
#' Columns keep their colours, groups, and labels. Columns that are new or whose
#' values changed get the highlight colour, as in [iso_mutate()].
#'
#' The function gets the data grouped by the row groups of the isotib, so
#' grouped verbs work by group. If the function sets or removes grouping, for
#' example with [dplyr::group_by()] or [dplyr::ungroup()], that grouping becomes
#' the row grouping of the result.
#'
#' To follow rows, `iso_step()` adds a temporary column, `.isotib_row`, to the
#' data before it calls the function, and removes the column after. A function
#' that works on every column, such as `dplyr::distinct()` with no columns
#' named, also sees this column. Name the columns to leave it out. Some
#' functions remove the column and change the number of rows, as
#' [dplyr::summarise()] does. Then `iso_step()` cannot follow the rows. It draws
#' the result with new styling and gives a warning. Use [iso_summarize()] for
#' summaries.
#'
#' @param x An isotib.
#' @param .f A function, or a formula as in [rlang::as_function()], that takes
#'   a data frame as its first argument and returns a data frame.
#' @param ... Further arguments passed on to `.f`.
#' @param .dropped What to do with rows that the step removes. `"remove"` leaves
#'   them out. `"ghost"` keeps them in place as faded cubes, to show what the
#'   step removed. Set how faded with `ghost` in [iso_theme()]. Ghost rows only
#'   appear in the picture. The next step that works on the data leaves them
#'   out.
#' @param .fill Colour for new and changed columns. Defaults to the highlight
#'   colour set in [iso_theme()].
#'
#' @return An isotib.
#' @seealso [iso_filter()], [iso_arrange()], [iso_select()], [iso_slice()],
#'   and [iso_drop_na()] for the common cases.
#' @export
#'
#' @examples
#' x <- isotib(mtcars[c(1:3, 5:7, 19:20), 1:4]) |>
#'   iso_colour(by = cyl, cols = cyl) |>
#'   iso_labels()
#'
#' iso_step(x, dplyr::filter, mpg > 20)
#' iso_step(x, \(d) dplyr::arrange(d, desc(hp)))
#' iso_step(x, dplyr::filter, mpg > 20, .dropped = "ghost")
iso_step <- function(x, .f, ..., .dropped = NULL, .fill = NULL) {
  check_isotib(x)
  check_colours(.fill)
  .f <- rlang::as_function(.f)
  .dropped <- rlang::arg_match0(
    .dropped %||% "remove",
    c("remove", "ghost"),
    arg_nm = ".dropped"
  )
  x <- drop_ghosts(x)
  if (row_id_col %in% names(x$data)) {
    cli::cli_abort("{.arg x} can't have a column named {.field {row_id_col}}.")
  }

  input <- x$data
  input[[row_id_col]] <- seq_len(nrow(input))
  input <- dplyr::group_by(input, dplyr::across(dplyr::all_of(x$by)))
  result <- .f(input, ...)
  if (!is.data.frame(result)) {
    cli::cli_abort(
      "{.arg .f} must return a data frame, not {.obj_type_friendly {result}}."
    )
  }
  by <- dplyr::group_vars(result)
  result <- tibble::as_tibble(dplyr::ungroup(result))

  from <- traced_rows(result, nrow(x$data))
  result[[row_id_col]] <- NULL
  if (is.null(from)) {
    cli::cli_warn(
      c(
        "Can't follow rows through this step, so row colours and labels are reset.",
        "i" = "For a summary, use {.fn iso_summarize}."
      )
    )
    check_dims(nrow(result), ncol(result))
    return(inherit_style(isotib(result), x))
  }

  out <- carry_style(result, x, from, .fill %||% x$theme$highlight)
  if (.dropped == "ghost") {
    out <- add_ghosts(out, x, from)
  }
  if (nrow(out$data) == 0) {
    cli::cli_abort(
      c(
        "The step leaves no rows to draw.",
        "i" = "Use {.code .dropped = \"ghost\"} to show the rows it removes."
      )
    )
  }
  regroup(out, x, from, by)
}

#' Show common row and column steps
#'
#' Wrappers around [iso_step()] for the steps that usually come between a table
#' and its summary. They apply [dplyr::filter()], [dplyr::arrange()],
#' [dplyr::select()], and [dplyr::slice()], and remove rows with missing values
#' as `tidyr::drop_na()` does. Rows keep their colours and labels through each
#' step.
#'
#' Like dplyr, `iso_arrange()` ignores row groups when it sorts. But the picture
#' of a grouped table always keeps each group together, so the rows of each
#' group stay together in sorted order.
#'
#' @inheritParams iso_step
#' @param ... Arguments for the dplyr verb. These are conditions for
#'   `iso_filter()`, sort keys for `iso_arrange()`, a selection for
#'   `iso_select()`, and row positions for `iso_slice()`. For `iso_drop_na()`,
#'   <[`tidy-select`][dplyr::dplyr_tidy_select]> the columns to check for
#'   missing values. With none, `iso_drop_na()` checks all columns.
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   id = 1:6,
#'   country = c("FR", "US", "BR", "FR", "US", "FR"),
#'   spend = c(1100, NA, 500, 1200, 1800, 600)
#' )
#' x <- isotib(df) |>
#'   iso_colour(by = country, cols = country) |>
#'   iso_labels(rows = id)
#'
#' iso_compose(
#'   x,
#'   iso_filter(x, country != "BR", .dropped = "ghost"),
#'   iso_drop_na(iso_filter(x, country != "BR")),
#'   labels = c("filter()", "drop_na()")
#' )
#'
#' iso_arrange(x, country)
#' iso_select(x, country, spend)
#' iso_slice(x, 1:3)
iso_filter <- function(x, ..., .dropped = NULL) {
  iso_step(x, dplyr::filter, ..., .dropped = .dropped)
}

#' @rdname iso_filter
#' @export
iso_arrange <- function(x, ...) {
  iso_step(x, dplyr::arrange, ...)
}

#' @rdname iso_filter
#' @export
iso_select <- function(x, ...) {
  iso_step(x, select_keeping_id, ...)
}

#' @rdname iso_filter
#' @export
iso_slice <- function(x, ..., .dropped = NULL) {
  iso_step(x, dplyr::slice, ..., .dropped = .dropped)
}

#' @rdname iso_filter
#' @export
iso_drop_na <- function(x, ..., .dropped = NULL) {
  check_isotib(x)
  cols <- if (...length() == 0) {
    names(x$data)
  } else {
    names(tidyselect::eval_select(rlang::expr(c(!!!enquos(...))), x$data))
  }
  iso_step(x, drop_incomplete, cols, .dropped = .dropped)
}

row_id_col <- ".isotib_row"

select_keeping_id <- function(data, ...) {
  dplyr::select(data, ..., dplyr::all_of(row_id_col))
}

drop_incomplete <- function(data, cols) {
  data[vctrs::vec_detect_complete(dplyr::ungroup(data)[cols]), ]
}

# Input row position of each result row, or NULL if rows can't be followed
traced_rows <- function(result, n) {
  ids <- result[[row_id_col]]
  if (is.null(ids)) {
    return(if (nrow(result) == n) seq_len(n) else NULL)
  }
  ok <- is.numeric(ids) && !anyNA(ids) && all(ids %in% seq_len(n))
  if (ok) as.integer(ids) else NULL
}

# An isotib of `result` whose rows and columns look as they did in `x`.
# `from` gives the row of `x` that each row of `result` came from.
carry_style <- function(result, x, from, highlight) {
  src <- match(names(result), x$cols$name)
  kept <- !is.na(src)
  changed <- !kept
  changed[kept] <- !mapply(
    function(new, old) identical(new, vctrs::vec_slice(old, from)),
    as.list(result)[kept],
    as.list(x$data)[src[kept]]
  )

  out <- inherit_style(new_isotib(result), x)
  out$rows$label <- x$rows$label[from]
  out$rows$group <- x$rows$group[from]
  out$fill[, kept] <- x$fill[from, src[kept], drop = FALSE]
  out$cols$group[kept] <- x$cols$group[src[kept]]
  out$cols$label[kept] <- x$cols$label[src[kept]]
  if (any(x$cols$group > 0)) {
    out$cols$group[!kept] <- max(x$cols$group) + 1L
  }
  out$fill[, changed] <- highlight
  out$data <- forget_inner_fill(out$data, changed)
  out
}

# Put the rows of `x` that `from` leaves out back in, as ghosts. They go
# where they were if the step kept the order of rows, and at the end if not.
add_ghosts <- function(out, x, from) {
  lost <- setdiff(seq_len(nrow(x$data)), from)
  if (length(lost) == 0) {
    return(out)
  }
  ghost_data <- vctrs::vec_slice(out$data, rep(NA_integer_, length(lost)))
  for (col in intersect(names(out$data), names(x$data))) {
    old <- vctrs::vec_slice(x$data[[col]], lost)
    if (identical(vctrs::vec_ptype(old), vctrs::vec_ptype(ghost_data[[col]]))) {
      ghost_data[[col]] <- old
    }
  }
  src <- match(names(out$data), x$cols$name)
  ghost_fill <- matrix(x$theme$fill, nrow = length(lost), ncol = ncol(out$data))
  ghost_fill[, !is.na(src)] <- x$fill[lost, src[!is.na(src)], drop = FALSE]

  in_order <- !is.unsorted(from, strictly = TRUE)
  pos <- if (in_order) c(from, lost) else seq_len(length(from) + length(lost))
  ord <- order(pos)
  out$data <- vctrs::vec_rbind(out$data, ghost_data)[ord, ]
  out$fill <- rbind(out$fill, ghost_fill)[ord, , drop = FALSE]
  out$rows <- vctrs::vec_rbind(
    out$rows,
    tibble::tibble(
      group = x$rows$group[lost],
      label = x$rows$label[lost],
      ghost = TRUE
    )
  )[ord, ]
  out
}

# Row groups of a step's result: from its dplyr grouping if the input or the
# result was grouped by columns, and carried from the input otherwise.
regroup <- function(out, x, from, by) {
  if (length(x$by) > 0 || length(by) > 0) {
    if (length(by) == 0) {
      out$rows$group <- rep(0L, nrow(out$data))
      out$by <- character()
      return(out)
    }
    return(set_row_groups(out, group_ids(out$data, by), by))
  }
  if (any(out$rows$group > 0)) {
    out <- set_row_groups(out, out$rows$group)
  }
  out
}

# Remove ghost rows before a step that works on the data
drop_ghosts <- function(x) {
  keep <- !x$rows$ghost
  if (all(keep)) {
    return(x)
  }
  x$data <- x$data[keep, , drop = FALSE]
  x$rows <- x$rows[keep, , drop = FALSE]
  x$fill <- x$fill[keep, , drop = FALSE]
  x
}
