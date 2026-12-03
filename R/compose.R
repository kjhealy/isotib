#' Arrange isotibs side by side
#'
#' Lays out several isotibs from left to right at a shared cube size, with
#' optional arrows between them, to show the steps of an operation.
#'
#' @param ... Isotibs, in order.
#' @param arrows Draw an arrow between neighbouring isotibs?
#' @param labels Optional character vector of labels for the steps between
#'   isotibs, one fewer than the number of isotibs. Drawn above the arrows.
#' @param gap Minimum space between neighbouring isotibs, in cube units. It
#'   grows where a label needs more room.
#' @param align Vertical alignment of the isotibs: `"center"`, `"top"`, or
#'   `"bottom"`.
#'
#' @return An `isotib_compose` object, which is drawn when printed and can be
#'   passed to [isotib_grob()], [iso_save()], and [iso_asp()].
#' @export
#'
#' @examples
#' before <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
#'   isotib() |>
#'   iso_rows(by = cyl, fill = TRUE, cols = cyl) |>
#'   iso_labels(rows = FALSE)
#' after <- iso_summarize(before, mpg = mean(mpg))
#'
#' iso_compose(before, after, labels = "summarize()")
iso_compose <- function(
  ...,
  arrows = TRUE,
  labels = NULL,
  gap = 2,
  align = c("center", "top", "bottom")
) {
  panels <- list(...)
  if (length(panels) == 0) {
    cli::cli_abort("{.arg ...} must contain at least one isotib.")
  }
  for (i in seq_along(panels)) {
    check_isotib(panels[[i]], arg = paste0("..", i))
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

  structure(
    list(
      panels = panels,
      arrows = arrows,
      labels = labels,
      gap = check_gap(gap),
      align = rlang::arg_match(align)
    ),
    class = "isotib_compose"
  )
}

#' @export
scene.isotib_compose <- function(x, ...) {
  theme <- x$panels[[1]]$theme
  scenes <- lapply(x$panels, scene)
  n_steps <- length(scenes) - 1

  labels <- text_rows(0, 0, x$labels %||% character(), hjust = 0.5, theme)
  inset <- 0.4
  gaps <- pmax(
    x$gap,
    c(labels$width, rep(0, n_steps))[seq_len(n_steps)] + 2 * inset
  )

  scenes <- place_panels(scenes, gaps, x$align)
  mid <- mean(range(unlist(lapply(scenes, function(s) s$bbox$v))))
  left <- vapply(scenes[-length(scenes)], function(s) s$bbox$u[2], numeric(1))
  right <- vapply(scenes[-1], function(s) s$bbox$u[1], numeric(1))

  arrows <- empty_arrows()
  if (x$arrows && n_steps > 0) {
    arrows <- data.frame(
      u0 = left + inset,
      u1 = right - inset,
      v = mid,
      colour = theme$label_colour,
      lwd = theme$outline_width * 1.5
    )
  }
  if (nrow(labels) > 0) {
    labels$u <- (left + right) / 2
    labels$v <- mid + 0.3 + labels$size / 2
  }

  merge_scenes(scenes, labels, arrows)
}

# Shift scenes so they sit left to right with `gaps` between bounding boxes
place_panels <- function(scenes, gaps, align) {
  edge <- 0
  for (i in seq_along(scenes)) {
    bbox <- scenes[[i]]$bbox
    dv <- switch(
      align,
      center = -mean(bbox$v),
      top = -bbox$v[2],
      bottom = -bbox$v[1]
    )
    scenes[[i]] <- shift_scene(scenes[[i]], du = edge - bbox$u[1], dv = dv)
    edge <- scenes[[i]]$bbox$u[2] + c(gaps, 0)[i]
  }
  scenes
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
    arrows = arrows
  )
}
