#' Draw the tables inside list-column cells at full size
#'
#' Draws an isotib with some of its list-column cells pulled out: each
#' chosen cell gets an arrow to a picture of the table it holds. It shows
#' what [iso_nest()] puts in each cell.
#'
#' The expanded tables keep the colours of their cells. Each table sits level
#' with its row, or below its cell for `direction = "below"`, where there is
#' room. The tables move apart only as far as they need to. A dot
#' marks the cell that each arrow starts from.
#'
#' Only cells that hold a data frame with at least one row and one column
#' can expand. `iso_expand()` skips other chosen cells, with a warning.
#'
#' @param x An isotib.
#' @param col <[`tidy-select`][dplyr::dplyr_tidy_select]> The list-column
#'   whose cells to expand. Must select exactly one column.
#' @param rows Rows whose cells to expand. Give row positions as they appear
#'   in the picture, or an expression that returns a logical vector, as in
#'   [iso_highlight()]. Defaults to all rows.
#' @param labels Optional character vector with one label per expanded table,
#'   drawn above the table, or below it for `direction = "below"`.
#' @param scale Size of the expanded tables, relative to `x`. Use a value
#'   below 1 to keep a figure with several expanded tables compact.
#' @param direction `"right"` puts the expanded tables in a column to the
#'   right of `x`. `"below"` puts them in a row under `x`. Its arrows cross
#'   the rows below each cell, so it suits short, wide tables best.
#' @param gap Distance from `x` to the expanded tables, in cube units.
#' @param spacing Minimum space between expanded tables, in cube units.
#'
#' @return An `isotib_compose` object. Printing the object draws it. It can also
#'   go to [isotib_grob()], [iso_save()], [iso_asp()], and [iso_compose()].
#' @export
#'
#' @examplesIf rlang::is_installed("tidyr")
#' df <- data.frame(
#'   country = rep(c("AU", "JP", "NZ"), each = 3),
#'   year = rep(2015:2017, 3),
#'   life_exp = c(82.4, 82.5, 82.6, 83.8, 84.0, 84.2, 81.4, 81.6, 81.8)
#' )
#' nested <- isotib(df) |>
#'   iso_colour(by = country) |>
#'   iso_labels(rows = FALSE) |>
#'   iso_nest(.by = country)
#'
#' iso_expand(nested, data, rows = country != "JP")
#' iso_expand(nested, data, scale = 0.6, direction = "below")
iso_expand <- function(
  x,
  col,
  rows = NULL,
  labels = NULL,
  scale = 1,
  direction = c("right", "below"),
  gap = 2,
  spacing = 1
) {
  check_isotib(x)
  direction <- rlang::arg_match(direction)
  col <- tidyselect::eval_select(enquo(col), x$data)
  if (length(col) != 1) {
    cli::cli_abort(
      c(
        "{.arg col} must select exactly one column.",
        "x" = "It selects {length(col)}."
      )
    )
  }
  if (!is_list_col(x$data[col])) {
    cli::cli_abort(
      "{.arg col} must be a list-column, not {.field {names(col)}}."
    )
  }
  rows <- select_rows(x, enquo(rows))
  cells <- x$data[[col]][rows]
  ok <- vapply(
    cells,
    function(cell) is.data.frame(cell) && nrow(cell) > 0 && ncol(cell) > 0,
    logical(1)
  )
  if (any(!ok)) {
    skipped <- rows[!ok]
    cli::cli_warn(
      "Skipping {cli::qty(length(skipped))}row{?s} {skipped}: only cells that hold a non-empty data frame can expand."
    )
  }
  rows <- rows[ok]
  if (length(rows) == 0) {
    cli::cli_abort("None of the chosen cells hold a table to expand.")
  }
  if (
    !is.null(labels) &&
      !(is.character(labels) && length(labels) == length(rows))
  ) {
    cli::cli_abort(
      "{.arg labels} must be a character vector of length {length(rows)}, one per expanded table."
    )
  }
  if (
    !rlang::is_scalar_double(scale) &&
      !rlang::is_scalar_integer(scale) ||
      !(scale > 0)
  ) {
    cli::cli_abort("{.arg scale} must be a single positive number.")
  }

  tables <- lapply(rows, function(i) expanded_table(x, i, col))
  structure(
    list(
      panels = c(list(x), tables),
      rows = rows,
      col = unname(col),
      labels = labels,
      scale = scale,
      direction = direction,
      gap = check_gap(gap),
      spacing = check_gap(spacing)
    ),
    class = c("isotib_expand", "isotib_compose")
  )
}

#' @export
scene.isotib_expand <- function(x, ...) {
  outer <- x$panels[[1]]
  theme <- outer$theme
  right <- x$direction == "right"
  inset <- 0.3
  base <- scene(outer)
  tables <- lapply(x$panels[-1], function(p) scale_scene(scene(p), x$scale))
  if (!is.null(x$labels)) {
    tables <- Map(label_table, tables, x$labels, list(theme), above = right)
  }

  col_x <- positions(outer$cols$group, outer$opts$col_gap)
  row_down <- positions(outer$rows$group, outer$opts$row_gap)
  row_y <- (max(row_down) - row_down)[x$rows]
  n <- length(row_y)
  # Arrows to the right start at the middle of the right edge of each cell's
  # front face. Arrows down start inside the cell, further right for lower
  # rows, so that no arrow runs through another arrow's start.
  anchor <- if (right) {
    iso_project(rep(col_x[x$col] + 1, n), row_y + 0.5, 0)
  } else {
    across <- if (n == 1) 0.5 else 0.25 + 0.5 * (rank(-row_y) - 1) / (n - 1)
    iso_project(col_x[x$col] + across, row_y + 0.5, 0)
  }

  end <- function(s) arrow_end(s, right, inset)
  if (right) {
    tables <- pack_tables(tables, anchor$v, "v", x$spacing, end)
    edge <- base$bbox$u[2] + x$gap
    tables <- lapply(tables, function(s) {
      shift_scene(s, du = edge - s$bbox$u[1])
    })
  } else {
    tables <- pack_tables(tables, anchor$u, "u", x$spacing, end)
    edge <- base$bbox$v[1] - x$gap
    tables <- lapply(tables, function(s) {
      shift_scene(s, dv = edge - s$bbox$v[2])
    })
  }
  ends <- lapply(tables, end)
  ends <- do.call(rbind, ends)

  arrows <- data.frame(
    u0 = anchor$u,
    v0 = anchor$v,
    u1 = ends[, 1],
    v1 = ends[, 2],
    head = TRUE,
    colour = theme$label_colour,
    lwd = theme$outline_width
  )
  merge_scenes(
    c(list(base, source_dots(anchor, theme)), tables),
    empty_texts(),
    arrows
  )
}

# Where the arrow to a table ends: at the middle of its left side, or just
# above the middle of its top
arrow_end <- function(s, right, inset) {
  if (right) {
    u <- min(s$polys$u)
    at <- abs(s$polys$u - u) < 1e-9
    c(u - inset, mean(range(s$polys$v[at])))
  } else {
    c(mean(range(s$polys$u)), s$bbox$v[2] + inset)
  }
}

# Add a label centred above a table, or below it
label_table <- function(scene, label, theme, above) {
  text <- text_rows(0, 0, label, hjust = 0.5, theme)
  text$u <- mean(range(scene$polys$u))
  half <- text_height(text) / 2
  text$v <- if (above) scene$bbox$v[2] + half else scene$bbox$v[1] - half
  scene$texts <- rbind(scene$texts, text)
  scene$bbox <- scene_bbox(scene)
  scene
}

# An isotib of the table in cell (i, col), coloured as the cell shows it
expanded_table <- function(x, i, col) {
  cell <- x$data[[col]][[i]]
  out <- new_isotib(tibble::as_tibble(dplyr::ungroup(cell)), x$theme, x$opts)
  out$fill[] <- inner_fill(cell, x$fill[i, col])
  out$opts$row_labels <- FALSE
  out$opts$col_labels <- TRUE
  out$opts$col_types <- FALSE
  out
}

# Place scenes along one axis ("v": top to bottom, "u": left to right) so
# that the point `end()` gives for each lies on its target where there is
# room. Scenes that would overlap move apart, keeping `spacing` between them,
# and the whole set then shifts so that it is on its targets on average.
pack_tables <- function(scenes, targets, axis, spacing, end) {
  k <- if (axis == "v") 2 else 1
  at <- function(s) end(s)[k]
  down <- axis == "v"
  shift_along <- function(s, d) {
    if (down) shift_scene(s, dv = d) else shift_scene(s, du = d)
  }
  edge <- NA
  for (i in order(targets, decreasing = down)) {
    s <- shift_along(scenes[[i]], targets[i] - at(scenes[[i]]))
    if (!is.na(edge)) {
      overlap <- if (down) {
        s$bbox$v[2] - (edge - spacing)
      } else {
        (edge + spacing) - s$bbox$u[1]
      }
      if (overlap > 0) {
        s <- shift_along(s, if (down) -overlap else overlap)
      }
    }
    scenes[[i]] <- s
    edge <- if (down) s$bbox$v[1] else s$bbox$u[2]
  }
  drift <- mean(targets - vapply(scenes, at, numeric(1)))
  lapply(scenes, shift_along, d = drift)
}

# Small squares that mark where each arrow starts
source_dots <- function(anchor, theme, size = 0.07) {
  n <- length(anchor$u)
  du <- size * c(-1, 1, 1, -1)
  dv <- size * c(-1, -1, 1, 1)
  new_scene(list(
    u = as.vector(outer(du, anchor$u, `+`)),
    v = as.vector(outer(dv, anchor$v, `+`)),
    fill = rep(theme$label_colour, n),
    col = rep(theme$label_colour, n),
    lwd = rep(theme$outline_width * 0.5, n)
  ))
}

# Scale a scene about the origin
scale_scene <- function(scene, s) {
  if (s == 1) {
    return(scene)
  }
  scene$polys$u <- scene$polys$u * s
  scene$polys$v <- scene$polys$v * s
  scene$polys$lwd <- scene$polys$lwd * s
  for (field in c("u", "v", "size", "width")) {
    scene$texts[[field]] <- scene$texts[[field]] * s
  }
  for (field in c("u0", "v0", "u1", "v1", "lwd")) {
    scene$arrows[[field]] <- scene$arrows[[field]] * s
  }
  scene$bbox <- lapply(scene$bbox, `*`, s)
  scene
}
