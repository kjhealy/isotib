#' Turn an isotib into a grob
#'
#' The grob scales itself to fill the viewport that holds it and keeps its
#' aspect ratio, so cubes, outlines, and labels stay in proportion at any
#' size. Use [iso_asp()] to get that aspect ratio.
#'
#' @param x An isotib, or a composition made with [iso_compose()].
#'
#' @return A grid grob.
#' @export
#'
#' @examples
#' g <- isotib_grob(isotib_dim(3, 4))
#' grid::grid.newpage()
#' grid::grid.draw(g)
isotib_grob <- function(x) {
  check_drawable(x)
  grid::gTree(scene = scene(x), cl = "isotib_grob")
}

#' Draw an isotib
#'
#' Printing or plotting an isotib draws it on a new page of the current
#' graphics device.
#'
#' @param x An isotib, or a composition made with [iso_compose()].
#' @param ... Ignored.
#'
#' @return `x`, invisibly.
#' @export
#'
#' @examples
#' x <- isotib_dim(3, 4)
#' print(x)
print.isotib <- function(x, ...) {
  grid::grid.newpage()
  grid::grid.draw(isotib_grob(x))
  invisible(x)
}

#' @rdname print.isotib
#' @export
plot.isotib <- print.isotib

#' @rdname print.isotib
#' @export
print.isotib_compose <- print.isotib

#' @rdname print.isotib
#' @export
plot.isotib_compose <- print.isotib

#' @exportS3Method grid::makeContent
makeContent.isotib_grob <- function(x) {
  width <- grid::convertWidth(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  height <- grid::convertHeight(
    grid::unit(1, "npc"),
    "inches",
    valueOnly = TRUE
  )
  fitted <- fit_scene(x$scene, width, height)
  scene <- fitted$scene
  scale <- fitted$scale
  bbox <- scene$bbox

  # Map cube units to the page
  to_x <- function(u) {
    grid::unit(width / 2 + (u - mean(bbox$u)) * scale, "inches")
  }
  to_y <- function(v) {
    grid::unit(height / 2 + (v - mean(bbox$v)) * scale, "inches")
  }

  grid::setChildren(
    x,
    grid::gList(
      polygon_grob(scene$polys, to_x, to_y, scale),
      text_grob(scene$texts, to_x, to_y, scale),
      arrow_grob(scene$arrows, to_x, to_y, scale)
    )
  )
}

# Scale a scene to fit the viewport, in inches per cube unit. Label widths
# are first estimated from font metrics alone, but some devices set text
# wider or narrower than that at small sizes (the Cairo PDF device rounds
# glyph advances, for example). So labels are measured again on the device
# at the size they will be drawn, and the scene is refitted to those widths.
#
# The scale only ever shrinks, and a scale is accepted only when the labels,
# measured at that same scale, fit. Device widths are a step function of
# font size, so a loop that could also grow the scale might oscillate across
# a step and stop at a scale where the labels do not fit.
#
# Devices whose label widths do not change with the font size are not
# measured at all.
#
# If the loop does not settle, bisection finds the largest scale at which
# the labels, measured at that scale, fit. The result then fits on any device
# whose text widths do not grow as the font size shrinks.
fit_scene <- function(scene, width, height, iterations = 20) {
  scale <- fit_scale(scene$bbox, width, height)
  if (nrow(scene$texts) == 0 || !device_scales_text(scene$texts, scale)) {
    return(list(scene = scene, scale = scale))
  }
  for (i in seq_len(iterations)) {
    trial <- measure_at(scene, scale, width, height)
    if (trial$fits) {
      return(list(scene = trial$scene, scale = scale))
    }
    scale <- trial$allowed
  }
  bisect_scale(scene, scale, width, height)
}

# Whether label widths on the device shrink with the font size. The Cairo
# devices on Windows can report the same width at any size. Their widths are
# no guide to fitting, so the estimates from font metrics are kept instead.
device_scales_text <- function(texts, scale) {
  full <- sum(device_text_width(texts, scale))
  half <- sum(device_text_width(texts, scale / 2))
  half < 0.75 * full
}

# Measure labels on the device at `scale`, and check that the scene fits
measure_at <- function(scene, scale, width, height) {
  scene$texts$width <- device_text_width(scene$texts, scale) / scale
  scene$bbox <- scene_bbox(scene)
  allowed <- fit_scale(scene$bbox, width, height)
  list(scene = scene, allowed = allowed, fits = allowed >= scale * (1 - 1e-9))
}

# Largest scale below `hi` at which the scene fits, with labels measured at
# that scale
bisect_scale <- function(scene, hi, width, height, steps = 30) {
  lo <- hi / 2
  best <- measure_at(scene, lo, width, height)
  for (i in seq_len(steps)) {
    if (best$fits) {
      break
    }
    hi <- lo
    lo <- lo / 2
    best <- measure_at(scene, lo, width, height)
  }
  for (i in seq_len(steps)) {
    mid <- (lo + hi) / 2
    trial <- measure_at(scene, mid, width, height)
    if (trial$fits) {
      lo <- mid
      best <- trial
    } else {
      hi <- mid
    }
  }
  list(scene = best$scene, scale = lo)
}

fit_scale <- function(bbox, width, height) {
  min(width / diff(bbox$u), height / diff(bbox$v))
}

# Width in inches of each label as the current device sets it
device_text_width <- function(texts, scale) {
  vapply(
    seq_len(nrow(texts)),
    function(i) {
      g <- grid::textGrob(
        texts$label[i],
        gp = grid::gpar(
          fontsize = texts$size[i] * scale * 72,
          fontfamily = texts$family[i]
        )
      )
      grid::convertWidth(grid::grobWidth(g), "inches", valueOnly = TRUE)
    },
    numeric(1)
  )
}

polygon_grob <- function(polys, to_x, to_y, scale) {
  grid::polygonGrob(
    x = to_x(polys$u),
    y = to_y(polys$v),
    id.lengths = rep(4, length(polys$u) / 4),
    gp = grid::gpar(
      fill = polys$fill,
      col = polys$col,
      lwd = polys$lwd * scale * 96,
      linejoin = "round"
    )
  )
}

text_grob <- function(texts, to_x, to_y, scale) {
  if (nrow(texts) == 0) {
    return(grid::nullGrob())
  }
  # grid justifies each line of a label on its own. Draw labels of several
  # lines from their left edge so that the lines stay aligned with one another
  block <- text_lines(texts$label) > 1 & texts$angle == 0
  u <- ifelse(block, texts$u - texts$hjust * texts$width, texts$u)
  grid::textGrob(
    label = texts$label,
    x = to_x(u),
    y = to_y(texts$v),
    hjust = ifelse(block, 0, texts$hjust),
    vjust = 0.5,
    rot = texts$angle,
    gp = grid::gpar(
      fontsize = texts$size * scale * 72,
      col = texts$colour,
      fontfamily = texts$family
    )
  )
}

arrow_grob <- function(arrows, to_x, to_y, scale) {
  if (nrow(arrows) == 0) {
    return(grid::nullGrob())
  }
  grid::grobTree(
    segment_grob(arrows[!arrows$head, ], to_x, to_y, scale, head = FALSE),
    segment_grob(arrows[arrows$head, ], to_x, to_y, scale, head = TRUE)
  )
}

# Line segments, either plain or ending in an arrowhead
segment_grob <- function(arrows, to_x, to_y, scale, head) {
  if (nrow(arrows) == 0) {
    return(grid::nullGrob())
  }
  tip <- grid::arrow(
    angle = 25,
    length = grid::unit(0.3 * scale, "inches"),
    type = "closed"
  )
  grid::segmentsGrob(
    x0 = to_x(arrows$u0),
    x1 = to_x(arrows$u1),
    y0 = to_y(arrows$v0),
    y1 = to_y(arrows$v1),
    arrow = if (head) tip,
    gp = grid::gpar(
      col = arrows$colour,
      fill = arrows$colour,
      lwd = arrows$lwd * scale * 96,
      lineend = if (head) "butt" else "round",
      linejoin = "mitre"
    )
  )
}

check_drawable <- function(x, arg = rlang::caller_arg(x), call = caller_env()) {
  if (!inherits(x, c("isotib", "isotib_compose"))) {
    cli::cli_abort(
      "{.arg {arg}} must be an {.cls isotib} or an {.cls isotib_compose}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
}
