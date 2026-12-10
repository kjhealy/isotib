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
  polys$lwd <- theme$outline_width

  texts <- rbind(
    if (x$opts$row_labels) row_label_texts(x$rows$label, row_y, theme),
    if (x$opts$col_labels) {
      col_label_texts(col_label_strings(x), col_x, max(row_y), theme)
    }
  )
  new_scene(polys, texts %||% empty_texts())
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
