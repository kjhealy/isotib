# Internal renderer. Adapted from the single-polygon approach of the isocubes
# package by Mike Cheng (MIT licence), simplified for a wall of cubes one
# layer deep and extended to continuous coordinates so gaps can be fractional.
#
# Coordinate system: x runs along the columns (up and to the right on the
# page), y is vertical, and z is depth (up and to the left). The viewer sees
# the top, the side at minimum x, and the front at minimum z of each cube.

# Project 3D points to the page, in cube units
iso_project <- function(x, y, z) {
  list(u = (x - z) * cos(pi / 6), v = (x + z) / 2 + y)
}

# Corner offsets of the three visible faces: top, side, front
face_template <- function(depth) {
  rbind(
    c(0, 1, 0),
    c(1, 1, 0),
    c(1, 1, depth),
    c(0, 1, depth),
    c(0, 0, 0),
    c(0, 1, 0),
    c(0, 1, depth),
    c(0, 0, depth),
    c(0, 0, 0),
    c(1, 0, 0),
    c(1, 1, 0),
    c(0, 1, 0)
  )
}

# Projected face polygons for unit cubes with minimum corners at (x, y, 0).
# Each polygon has four vertices; there are three polygons per cube.
cube_polygons <- function(
  x,
  y,
  fill,
  depth = 1,
  shade = c(0.12, 0.3),
  outline = NULL
) {
  ord <- paint_order(x, y)
  x <- x[ord]
  y <- y[ord]
  fill <- fill[ord]

  tmpl <- face_template(depth)
  proj <- iso_project(
    rep(x, each = 12) + tmpl[, 1],
    rep(y, each = 12) + tmpl[, 2],
    tmpl[, 3]
  )
  face_fill <- rbind(
    shade_colour(fill, shade[1]),
    shade_colour(fill, shade[2]),
    fill
  )
  polys <- list(u = proj$u, v = proj$v, fill = as.vector(face_fill))
  if (!is.null(outline)) {
    polys$col <- rep(rep_len(outline, length(ord))[ord], each = 3)
  }
  polys
}

# Back-to-front order: larger x is further away, and lower cubes are drawn
# before the cubes above them.
paint_order <- function(x, y) {
  order(-x, y)
}

# Darken (amount > 0) or lighten (amount < 0) colours, keeping alpha
shade_colour <- function(colour, amount) {
  mat <- grDevices::col2rgb(colour, alpha = TRUE)
  target <- if (amount >= 0) 0 else 255
  mat[1:3, ] <- mat[1:3, ] + (target - mat[1:3, ]) * abs(amount)
  out <- grDevices::rgb(mat[1, ], mat[2, ], mat[3, ], maxColorValue = 255)
  opaque <- mat[4, ] == 255
  out[!opaque] <- grDevices::rgb(
    mat[1, !opaque],
    mat[2, !opaque],
    mat[3, !opaque],
    mat[4, !opaque],
    maxColorValue = 255
  )
  out
}

# A scene is everything needed to draw, in cube units: face polygons, text,
# arrows, and the bounding box of all three.
new_scene <- function(polys, texts = empty_texts(), arrows = empty_arrows()) {
  scene <- list(polys = polys, texts = texts, arrows = arrows)
  scene$bbox <- scene_bbox(scene)
  scene
}

empty_texts <- function() {
  data.frame(
    u = numeric(),
    v = numeric(),
    label = character(),
    hjust = numeric(),
    angle = numeric(),
    size = numeric(),
    colour = character(),
    family = character(),
    width = numeric()
  )
}

empty_arrows <- function() {
  data.frame(
    u0 = numeric(),
    v0 = numeric(),
    u1 = numeric(),
    v1 = numeric(),
    head = logical(),
    colour = character(),
    lwd = numeric()
  )
}

text_rows <- function(u, v, label, hjust, theme, angle = 0) {
  if (length(label) == 0) {
    return(empty_texts())
  }
  size <- theme$label_size
  data.frame(
    u = u,
    v = v,
    label = label,
    hjust = hjust,
    angle = angle,
    size = size,
    colour = theme$label_colour,
    family = theme$label_family,
    width = text_em_width(label, theme$label_family) * size
  )
}

scene_bbox <- function(scene, pad = 0.1) {
  text <- text_corners(scene$texts)
  u <- c(scene$polys$u, text$u, scene$arrows$u0, scene$arrows$u1)
  v <- c(scene$polys$v, text$v, scene$arrows$v0, scene$arrows$v1)
  list(u = range(u) + c(-pad, pad), v = range(v) + c(-pad, pad))
}

# Corners of the rectangle each label occupies, allowing for rotation
text_corners <- function(texts) {
  theta <- texts$angle * pi / 180
  along <- cbind(-texts$hjust, 1 - texts$hjust, 1 - texts$hjust, -texts$hjust) *
    texts$width
  across <- outer(text_height(texts) / 2, c(-1, -1, 1, 1))
  list(
    u = as.vector(texts$u + along * cos(theta) - across * sin(theta)),
    v = as.vector(texts$v + along * sin(theta) + across * cos(theta))
  )
}

# Height of each label in cube units: one line, plus a line height for each
# further line, as grid sets them
text_height <- function(texts) {
  texts$size * (1 + line_height * (text_lines(texts$label) - 1))
}

line_height <- 1.2

text_lines <- function(labels) {
  lengths(regmatches(labels, gregexpr("\n", labels))) + 1L
}

# Move a scene on the page
shift_scene <- function(scene, du = 0, dv = 0) {
  scene$polys$u <- scene$polys$u + du
  scene$polys$v <- scene$polys$v + dv
  scene$texts$u <- scene$texts$u + du
  scene$texts$v <- scene$texts$v + dv
  scene$arrows$u0 <- scene$arrows$u0 + du
  scene$arrows$u1 <- scene$arrows$u1 + du
  scene$arrows$v0 <- scene$arrows$v0 + dv
  scene$arrows$v1 <- scene$arrows$v1 + dv
  scene$bbox$u <- scene$bbox$u + du
  scene$bbox$v <- scene$bbox$v + dv
  scene
}

# Width of strings in ems: the width of the widest line. Measured with
# systemfonts, which resolves font families the same way the ragg, svglite,
# and Cairo devices do, so that installed fonts are measured as themselves
# and not as a substitute.
text_em_width <- function(labels, family = "") {
  if (length(labels) == 0) {
    return(numeric())
  }
  lines <- strsplit(labels, "\n", fixed = TRUE)
  lines[lengths(lines) == 0] <- ""
  family <- rep_len(family, length(labels))
  size <- 72
  widths <- systemfonts::string_width(
    unlist(lines),
    family = rep(family, lengths(lines)),
    size = size,
    res = 72
  )
  widest <- vapply(
    split(widths, rep(seq_along(lines), lengths(lines))),
    max,
    numeric(1)
  )
  unname(widest) / size
}
