#' Show the result of a join
#'
#' Joins two isotibs as the dplyr join functions join data frames, and
#' returns an isotib of the result in which every cell keeps the colour it
#' had in the table it came from. Columns from `x` look as they did in `x`,
#' row by row, and columns from `y` look as they did in the row of `y` that
#' matched. Cells that the join fills with `NA`, because a row had no match,
#' are painted with the `missing` colour set in [iso_theme()].
#'
#' Key columns take their colours from `x`, or from `y` for rows that only
#' `y` supplies, as in a full or right join. Use `.key_fill` to paint them
#' instead.
#'
#' Filtering joins (`"semi"` and `"anti"`) keep only columns from `x`. They
#' work like [iso_filter()], and can show the rows they drop as ghosts.
#'
#' Mutating joins keep the row groups of `x`, as dplyr does.
#'
#' @param x,y Isotibs to join. The result takes its theme and options from
#'   `x`.
#' @param by The columns to join by, as in [dplyr::left_join()]: a character
#'   vector, a named character vector for keys with different names, or
#'   [dplyr::join_by()]. `NULL` joins by all columns with the same name.
#' @param type The kind of join: `"left"`, `"inner"`, `"right"`, `"full"`,
#'   `"semi"`, or `"anti"`.
#' @param ... Further arguments passed on to the dplyr join function, such as
#'   `suffix` or `relationship`.
#' @param .key_fill Optional colour for the key columns of the result.
#' @param .dropped For `"semi"` and `"anti"` joins, what to do with the rows
#'   of `x` the join drops, as in [iso_step()].
#'
#' @return An isotib.
#' @export
#'
#' @examples
#' people <- data.frame(name = c("Ana", "Ben", "Cai"), dept = c("A", "B", "C"))
#' depts <- data.frame(dept = c("A", "B", "D"), floor = c(1, 2, 4))
#'
#' x <- isotib(people) |>
#'   iso_highlight(fill = "#FFFFBF") |>
#'   iso_labels(rows = FALSE)
#' y <- isotib(depts) |>
#'   iso_highlight(fill = "#FFBFFF") |>
#'   iso_labels(rows = FALSE)
#'
#' iso_join(x, y, by = "dept")
#' iso_join(x, y, by = "dept", type = "full")
#' iso_join(x, y, by = "dept", type = "anti", .dropped = "ghost")
iso_join <- function(
  x,
  y,
  by = NULL,
  type = c("left", "inner", "right", "full", "semi", "anti"),
  ...,
  .key_fill = NULL,
  .dropped = NULL
) {
  check_isotib(x)
  check_isotib(y)
  check_colours(.key_fill)
  type <- rlang::arg_match(type)
  y <- drop_ghosts(y)
  keys <- join_keys(x$data, y$data, by)
  by <- keys$by

  if (type %in% c("semi", "anti")) {
    join <- if (type == "semi") dplyr::semi_join else dplyr::anti_join
    return(iso_step(x, join, y$data, by = by, ..., .dropped = .dropped))
  }
  if (!is.null(.dropped)) {
    cli::cli_abort(
      "{.arg .dropped} only applies to {.val semi} and {.val anti} joins."
    )
  }

  x <- drop_ghosts(x)
  join <- switch(
    type,
    left = dplyr::left_join,
    inner = dplyr::inner_join,
    right = dplyr::right_join,
    full = dplyr::full_join
  )
  x_id <- ".isotib_row_x"
  y_id <- ".isotib_row_y"
  xd <- x$data
  yd <- y$data
  xd[[x_id]] <- seq_len(nrow(xd))
  yd[[y_id]] <- seq_len(nrow(yd))
  result <- join(xd, yd, by = by, ...)

  rows <- cbind(result[[x_id]], result[[y_id]])
  result[[x_id]] <- NULL
  result[[y_id]] <- NULL
  cols <- join_columns(names(result), x, y, keys, rlang::list2(...)[["suffix"]])

  out <- assemble(
    result,
    list(x, y),
    rows,
    cols,
    highlight = x$theme$highlight,
    missing = x$theme$missing
  )
  if (!is.null(.key_fill)) {
    out$fill[, names(result) %in% keys$x] <- .key_fill
  }
  if (length(x$by) > 0 && all(x$by %in% names(result))) {
    out <- set_row_groups(out, group_ids(out$data, x$by), x$by)
  }
  out
}

# Key columns in x and y, and a `by` value for dplyr
join_keys <- function(x, y, by, call = caller_env()) {
  if (is.null(by)) {
    common <- intersect(names(x), names(y))
    if (length(common) == 0) {
      cli::cli_abort(
        "{.arg x} and {.arg y} have no columns in common to join by.",
        call = call
      )
    }
    return(list(x = common, y = common, equal = common, by = common))
  }
  if (inherits(by, "dplyr_join_by")) {
    equal <- by$x[by$condition == "=="]
    return(list(x = by$x, y = by$y, equal = equal, by = by))
  }
  if (!is.character(by)) {
    cli::cli_abort(
      "{.arg by} must be a character vector, {.fn dplyr::join_by}, or {.code NULL}.",
      call = call
    )
  }
  by_x <- names(by) %||% by
  by_x[by_x == ""] <- by[by_x == ""]
  list(x = by_x, y = unname(by), equal = by_x, by = by)
}

# Where each result column came from in x (first row) and y (second row).
# Equality keys come from x, and from y for rows only y supplies. Other
# columns that x and y share are told apart by their suffixes.
join_columns <- function(result_names, x, y, keys, suffix = NULL) {
  suffix <- suffix %||% c(".x", ".y")
  x_names <- x$cols$name
  y_names <- y$cols$name
  shared <- setdiff(intersect(x_names, y_names), keys$equal)

  x_source <- result_names
  y_source <- result_names
  for (name in shared) {
    x_source[result_names == paste0(name, suffix[1])] <- name
    y_source[result_names == paste0(name, suffix[2])] <- name
  }
  in_x <- match(x_source, x_names)
  in_y <- match(y_source, y_names)
  in_y[!is.na(in_x) & !result_names %in% keys$equal] <- NA
  key_y <- keys$y[match(result_names, keys$x)]
  is_key <- result_names %in% keys$equal
  in_y[is_key] <- match(key_y[is_key], y_names)
  rbind(in_x, in_y)
}
