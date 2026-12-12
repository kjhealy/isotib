#' Arrange isotibs side by side or stacked
#'
#' Lays out several isotibs at a shared cube size, with optional arrows between
#' them, to show the steps of an operation. A composition can be a panel of
#' another composition. Use this to stack rows of steps or to put alternatives
#' next to each other. To send one input to several results, see [iso_branch()].
#'
#' @param ... Isotibs or compositions, in order.
#' @param arrows Draw an arrow between neighbouring panels?
#' @param labels Optional character vector of labels for the steps between
#'   panels, one fewer than the number of panels. Drawn beside the arrows. A
#'   label can have several lines, separated by `"\n"`. The lines are
#'   left-aligned, and their leading spaces are kept, so indented code keeps
#'   its shape.
#' @param label_wrap Optional width in characters at which to wrap labels
#'   that have no newlines of their own. Lines break only at spaces, and each
#'   line after the first is indented by two spaces. A word longer than the
#'   width stays whole. `NULL` does not wrap.
#' @param gap Minimum space between neighbouring panels, in cube units. It
#'   grows where a label needs more room.
#' @param align Alignment of the panels across the direction of travel.
#'   `"center"` works for all compositions. Use `"top"` or `"bottom"` for a
#'   horizontal composition, and `"left"` or `"right"` for a vertical one.
#' @param direction `"horizontal"` places panels from left to right.
#'   `"vertical"` stacks them from top to bottom.
#'
#' @return An `isotib_compose` object. Printing the object draws it. It can also
#'   go to [isotib_grob()], [iso_save()], [iso_asp()], and [iso_compose()].
#' @export
#'
#' @examples
#' before <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
#'   isotib() |>
#'   iso_rows(by = cyl, fill = TRUE, cols = cyl) |>
#'   iso_labels(rows = FALSE)
#' summarized <- iso_summarize(before, mpg = mean(mpg))
#' mutated <- iso_mutate(before, ratio = hp / mpg)
#'
#' iso_compose(before, summarized, labels = "summarize()")
#'
#' # Stack two rows of steps at one cube size
#' iso_compose(
#'   iso_compose(before, mutated, labels = "mutate()"),
#'   iso_compose(before, summarized, labels = "summarize()"),
#'   direction = "vertical",
#'   arrows = FALSE,
#'   align = "left"
#' )
iso_compose <- function(
  ...,
  arrows = TRUE,
  labels = NULL,
  label_wrap = NULL,
  gap = 2,
  align = "center",
  direction = c("horizontal", "vertical")
) {
  panels <- list(...)
  if (length(panels) == 0) {
    cli::cli_abort("{.arg ...} must contain at least one isotib.")
  }
  for (i in seq_along(panels)) {
    check_drawable(panels[[i]], arg = paste0("..", i))
  }
  n_steps <- length(panels) - 1
  if (
    !is.null(labels) && !(is.character(labels) && length(labels) == n_steps)
  ) {
    cli::cli_abort(
      "{.arg labels} must be a character vector of length {n_steps}, one per step."
    )
  }
  if (!rlang::is_bool(arrows)) {
    cli::cli_abort("{.arg arrows} must be {.code TRUE} or {.code FALSE}.")
  }
  direction <- rlang::arg_match(direction)
  sides <- if (direction == "horizontal") {
    c("top", "bottom")
  } else {
    c("left", "right")
  }
  align <- rlang::arg_match0(align, c("center", sides))

  structure(
    list(
      panels = panels,
      arrows = arrows,
      labels = wrap_labels(labels, label_wrap),
      gap = check_gap(gap),
      align = align,
      direction = direction
    ),
    class = "isotib_compose"
  )
}

#' @export
scene.isotib_compose <- function(x, ...) {
  theme <- first_theme(x)
  horizontal <- x$direction == "horizontal"
  scenes <- lapply(x$panels, scene)
  n_steps <- length(scenes) - 1

  labels <- text_rows(
    0,
    0,
    x$labels %||% character(),
    hjust = if (horizontal) 0.5 else 0,
    theme
  )
  inset <- 0.4
  gaps <- rep(x$gap, n_steps)
  if (nrow(labels) > 0) {
    room <- if (horizontal) labels$width else text_height(labels)
    gaps <- pmax(gaps, room + 2 * inset)
  }

  scenes <- place_panels(scenes, gaps, x$align, horizontal)
  steps <- step_segments(scenes, inset, horizontal)

  arrows <- empty_arrows()
  if (x$arrows && n_steps > 0) {
    arrows <- data.frame(
      steps,
      head = TRUE,
      colour = theme$label_colour,
      lwd = theme$outline_width * 1.5
    )
  }
  if (nrow(labels) > 0) {
    offset <- 0.3
    labels$u <- (steps$u0 + steps$u1) / 2 + if (horizontal) 0 else offset
    labels$v <- (steps$v0 + steps$v1) /
      2 +
      if (horizontal) offset + text_height(labels) / 2 else 0
  }

  merge_scenes(scenes, labels, arrows)
}

# Wrap step labels at `width` characters, breaking only at spaces. Labels
# with newlines of their own are left as they are.
wrap_labels <- function(labels, width, call = caller_env()) {
  if (is.null(width)) {
    return(labels)
  }
  if (!rlang::is_scalar_integerish(width) || width < 1) {
    cli::cli_abort(
      "{.arg label_wrap} must be a single positive whole number or {.code NULL}.",
      call = call
    )
  }
  if (is.null(labels)) {
    return(labels)
  }
  vapply(labels, wrap_label, character(1), width = width, USE.NAMES = FALSE)
}

wrap_label <- function(label, width) {
  if (grepl("\n", label, fixed = TRUE) || nchar(label) <= width) {
    return(label)
  }
  words <- strsplit(trimws(label), " +")[[1]]
  lines <- character()
  line <- words[1]
  for (word in words[-1]) {
    if (nchar(line) + 1 + nchar(word) <= width) {
      line <- paste(line, word)
    } else {
      lines <- c(lines, line)
      line <- paste0("  ", word)
    }
  }
  paste(c(lines, line), collapse = "\n")
}

# The theme that styles arrows and step labels: that of the first isotib
first_theme <- function(x) {
  while (!is_isotib(x)) {
    x <- x$panels[[1]]
  }
  x$theme
}

# Shift scenes so they sit one after another with `gaps` between their
# bounding boxes: left to right, or top to bottom
place_panels <- function(scenes, gaps, align, horizontal) {
  edge <- 0
  gaps <- c(gaps, 0)
  for (i in seq_along(scenes)) {
    bbox <- scenes[[i]]$bbox
    if (horizontal) {
      du <- edge - bbox$u[1]
      dv <- -switch(
        align,
        center = mean(bbox$v),
        top = bbox$v[2],
        bottom = bbox$v[1]
      )
      edge <- bbox$u[2] + du + gaps[i]
    } else {
      du <- -switch(
        align,
        center = mean(bbox$u),
        left = bbox$u[1],
        right = bbox$u[2]
      )
      dv <- edge - bbox$v[2]
      edge <- bbox$v[1] + dv - gaps[i]
    }
    scenes[[i]] <- shift_scene(scenes[[i]], du = du, dv = dv)
  }
  scenes
}

# The line from each panel to the next, along the middle of the composition
step_segments <- function(scenes, inset, horizontal) {
  n <- length(scenes)
  across <- if (horizontal) "v" else "u"
  mid <- mean(range(unlist(lapply(scenes, function(s) s$bbox[[across]]))))
  from <- scenes[-n]
  to <- scenes[-1]
  if (horizontal) {
    data.frame(
      u0 = vapply(from, function(s) s$bbox$u[2], numeric(1)) + inset,
      v0 = rep(mid, n - 1),
      u1 = vapply(to, function(s) s$bbox$u[1], numeric(1)) - inset,
      v1 = rep(mid, n - 1)
    )
  } else {
    data.frame(
      u0 = rep(mid, n - 1),
      v0 = vapply(from, function(s) s$bbox$v[1], numeric(1)) - inset,
      u1 = rep(mid, n - 1),
      v1 = vapply(to, function(s) s$bbox$v[2], numeric(1)) + inset
    )
  }
}

merge_scenes <- function(scenes, texts, arrows) {
  polys <- lapply(scenes, function(s) {
    n <- length(s$polys$u) / 4
    s$polys$col <- rep_len(s$polys$col, n)
    s$polys$lwd <- rep_len(s$polys$lwd, n)
    s$polys
  })
  combine <- function(field) unlist(lapply(polys, `[[`, field))
  new_scene(
    polys = list(
      u = combine("u"),
      v = combine("v"),
      fill = combine("fill"),
      col = combine("col"),
      lwd = combine("lwd")
    ),
    texts = do.call(rbind, c(lapply(scenes, `[[`, "texts"), list(texts))),
    arrows = do.call(rbind, c(lapply(scenes, `[[`, "arrows"), list(arrows)))
  )
}
