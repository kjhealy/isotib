# Turn a specification into a scene in cube units
scene <- function(x, ...) {
  UseMethod("scene")
}

#' @export
scene.isotib <- function(x, ...) {
  theme <- x$theme
  col_x <- positions(x$cols$group, x$opts$col_gap)
  row_down <- positions(x$rows$group, x$opts$row_gap)
  row_y <- max(row_down) - row_down

  ghost <- rep(x$rows$ghost, times = length(col_x))
  fill <- as.vector(x$fill)
  # Cells of list columns are pale, so what they hold stands out
  in_list <- rep(is_list_col(x$data), each = length(row_y))
  fill[in_list] <- shade_colour(fill[in_list], -list_cell_light)
  fill[ghost] <- shade_colour(fill[ghost], -theme$ghost)
  outline <- rep(theme$outline, length(fill))
  # Outlines fade less than fills, so ghost cubes keep their shape
  outline[ghost] <- shade_colour(outline[ghost], -theme$ghost * 0.6)
  polys <- cube_polygons(
    x = rep(col_x, each = length(row_y)),
    y = rep(row_y, times = length(col_x)),
    fill = fill,
    depth = theme$depth,
    shade = theme$shade,
    outline = outline
  )
  polys$lwd <- rep(theme$outline_width, length(polys$fill))
  polys <- add_list_cells(polys, x, col_x, row_y)

  texts <- rbind(
    if (x$opts$row_labels) row_label_texts(x$rows$label, row_y, theme),
    if (x$opts$col_labels) {
      col_label_texts(col_label_strings(x), col_x, max(row_y), theme)
    }
  )
  new_scene(polys, texts %||% empty_texts())
}

# How much paler a list-column cell is than its fill colour
list_cell_light <- 0.7

# Largest inner table drawn in a cell, in rows and columns
list_cell_max <- c(6, 4)

is_list_col <- function(data) {
  vapply(data, function(col) is.list(col) && !is.data.frame(col), logical(1))
}

# Draw what each list-column cell holds on the front face of its cube: a
# small grid for a data frame, one square per inner cell, and a diamond for
# anything else. NULL cells stay empty.
add_list_cells <- function(polys, x, col_x, row_y) {
  cols <- which(is_list_col(x$data))
  if (length(cols) == 0) {
    return(polys)
  }
  theme <- x$theme
  marks <- list()
  for (j in cols) {
    for (i in seq_along(row_y)) {
      mark <- cell_mark(
        x$data[[j]][[i]],
        x$fill[i, j],
        theme$outline,
        col_x[j],
        row_y[i]
      )
      if (is.null(mark)) {
        next
      }
      if (x$rows$ghost[i]) {
        mark$fill <- shade_colour(mark$fill, -theme$ghost)
        mark$col <- shade_colour(mark$col, -theme$ghost * 0.6)
      }
      marks[[length(marks) + 1]] <- mark
    }
  }
  if (length(marks) == 0) {
    return(polys)
  }
  combine <- function(field) unlist(lapply(marks, `[[`, field))
  fill <- combine("fill")
  list(
    u = c(polys$u, combine("u")),
    v = c(polys$v, combine("v")),
    fill = c(polys$fill, fill),
    col = c(polys$col, combine("col")),
    lwd = c(polys$lwd, rep(theme$outline_width * 0.5, length(fill)))
  )
}

# Polygons on the front face of the cube at (x, y) for one cell's value. A
# table too big to draw in full shows its first rows and columns, with three
# dots in the last row or column slot to show that there is more.
cell_mark <- function(value, fill, outline, x, y, margin = 0.14) {
  if (is.null(value)) {
    return(NULL)
  }
  if (!is.data.frame(value)) {
    r <- 0.22
    p <- iso_project(x + 0.5 + c(0, r, 0, -r), y + 0.5 + c(-r, 0, r, 0), 0)
    return(list(u = p$u, v = p$v, fill = fill, col = outline))
  }
  fills <- inner_fill(value, fill)
  if (length(fills) == 0) {
    # An empty table: an empty frame
    fills <- matrix(shade_colour(fill, -list_cell_light), 1, 1)
  }
  more <- dim(fills) > list_cell_max
  slots <- pmin(dim(fills), list_cell_max)
  shown <- slots - more
  w <- (1 - 2 * margin) / slots[2]
  h <- (1 - 2 * margin) / slots[1]
  left <- x + margin
  top <- y + 1 - margin

  a <- rep(seq_len(shown[1]), times = shown[2])
  b <- rep(seq_len(shown[2]), each = shown[1])
  x0 <- left + (b - 1) * w
  y1 <- top - (a - 1) * h
  boxes <- list(
    x = as.vector(rbind(x0, x0 + w, x0 + w, x0)),
    y = as.vector(rbind(y1 - h, y1 - h, y1, y1)),
    fill = as.vector(fills[seq_len(shown[1]), seq_len(shown[2])])
  )

  # Three dots along the last row slot, and down the last column slot
  dot_x <- dot_y <- numeric()
  if (more[1]) {
    dot_x <- c(dot_x, left + shown[2] * w * c(0.3, 0.5, 0.7))
    dot_y <- c(dot_y, rep(top - (slots[1] - 0.5) * h, 3))
  }
  if (more[2]) {
    dot_x <- c(dot_x, rep(left + (slots[2] - 0.5) * w, 3))
    dot_y <- c(dot_y, top - shown[1] * h * c(0.3, 0.5, 0.7))
  }
  d <- 0.02
  dots <- list(
    x = as.vector(rbind(dot_x - d, dot_x + d, dot_x + d, dot_x - d)),
    y = as.vector(rbind(dot_y - d, dot_y - d, dot_y + d, dot_y + d)),
    fill = rep(outline, length(dot_x))
  )

  p <- iso_project(c(boxes$x, dots$x), c(boxes$y, dots$y), 0)
  list(
    u = p$u,
    v = p$v,
    fill = c(boxes$fill, dots$fill),
    col = rep(outline, length(boxes$fill) + length(dots$fill))
  )
}

# Positions of consecutive unit cubes, with `gap` wherever the group changes
positions <- function(group, gap) {
  n <- length(group)
  if (n == 1) {
    return(0)
  }
  c(0, cumsum(1 + gap * (group[-1] != group[-n])))
}

# Row labels sit to the left of the side face of the first column
row_label_texts <- function(labels, row_y, theme, pad = 0.25) {
  at <- iso_project(0, row_y + 0.5, theme$depth)
  text_rows(at$u - pad, at$v, labels, hjust = 1, theme)
}

# Column labels sit at the middle of the back edge of each column's top face.
# Slanted labels run out from the edge along the depth axis; flat labels are
# horizontal and end at the edge.
col_label_texts <- function(labels, col_x, top_y, theme, pad = 0.12) {
  at <- iso_project(col_x + 0.5, top_y + 1, theme$depth)
  if (theme$col_label_style == "flat") {
    v <- at$v + 0.1 + theme$label_size / 2
    return(text_rows(at$u - pad, v, labels, hjust = 1, theme))
  }
  text_rows(
    at$u - pad * cos(pi / 6),
    at$v + pad / 2,
    labels,
    hjust = 1,
    theme,
    angle = -30
  )
}
