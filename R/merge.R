#' Merge several isotibs into one result
#'
#' Stacks the inputs on the left and places the result on the right. An arrow
#' from each input joins the others and continues to the result. `iso_merge()`
#' is the counterpart of [iso_branch()]. Use it for operations that take several
#' tables and return one, such as [iso_join()], [iso_bind_rows()], and
#' [iso_bind_cols()].
#'
#' @param ... The inputs: isotibs or compositions, from top to bottom.
#' @param into The result: an isotib or a composition.
#' @param label Optional label drawn above the arrow into the result. It can
#'   have several lines, separated by `"\n"`. The last line sits just above
#'   the arrow.
#' @inheritParams iso_compose
#' @param gap Minimum length of the arrow into the result, in cube units. It
#'   grows where the label needs more room.
#' @param spacing Vertical space between inputs, in cube units.
#'
#' @return An `isotib_compose` object. Printing the object draws it. It can also
#'   go to [isotib_grob()], [iso_save()], [iso_asp()], and [iso_compose()].
#' @export
#'
#' @examples
#' a <- isotib(data.frame(x = 1:3, y = c("a", "b", "c"))) |>
#'   iso_highlight(fill = "#FFFFBF")
#' b <- isotib(data.frame(x = 4:5, y = c("d", "e"))) |>
#'   iso_highlight(fill = "#FFBFFF")
#'
#' iso_merge(a, b, into = iso_bind_rows(a, b), label = "bind_rows()")
iso_merge <- function(
  ...,
  into,
  label = NULL,
  label_wrap = NULL,
  gap = 2,
  spacing = 1.5
) {
  inputs <- list(...)
  if (length(inputs) == 0) {
    cli::cli_abort("{.arg ...} must contain at least one isotib to merge.")
  }
  for (i in seq_along(inputs)) {
    check_drawable(inputs[[i]], arg = paste0("..", i))
  }
  check_drawable(into)
  if (!is.null(label) && !rlang::is_string(label)) {
    cli::cli_abort("{.arg label} must be a single string.")
  }

  structure(
    list(
      panels = c(inputs, list(into)),
      labels = wrap_labels(label, label_wrap),
      gap = check_gap(gap),
      spacing = check_gap(spacing)
    ),
    class = c("isotib_merge", "isotib_compose")
  )
}

#' @export
scene.isotib_merge <- function(x, ...) {
  theme <- first_theme(x)
  inset <- 0.4
  stem <- 0.8

  n <- length(x$panels) - 1
  inputs <- lapply(x$panels[seq_len(n)], scene)
  into <- scene(x$panels[[n + 1]])
  labels <- text_rows(0, 0, x$labels %||% character(), hjust = 0.5, theme)
  arm <- max(x$gap, labels$width + 2 * inset)

  # Stack the inputs with their right edges lined up, then put the result to
  # their right, centred on the stack
  inputs <- place_panels(inputs, rep(x$spacing, n - 1), "right", FALSE)
  stack_u <- max(vapply(inputs, function(s) s$bbox$u[2], numeric(1)))
  stack_v <- range(unlist(lapply(inputs, function(s) s$bbox$v)))
  root <- mean(stack_v)
  trunk <- stack_u + inset + stem
  tip <- trunk + arm - inset
  into <- shift_scene(
    into,
    du = trunk + arm - into$bbox$u[1],
    dv = root - mean(into$bbox$v)
  )

  starts <- vapply(inputs, function(s) mean(s$bbox$v), numeric(1))
  arrows <- data.frame(
    u0 = c(rep(stack_u + inset, n), trunk, trunk),
    v0 = c(starts, min(starts, root), root),
    u1 = c(rep(trunk, n), trunk, tip),
    v1 = c(starts, max(starts, root), root),
    head = c(rep(FALSE, n), FALSE, TRUE),
    colour = theme$label_colour,
    lwd = theme$outline_width * 1.5
  )
  if (nrow(labels) > 0) {
    labels$u <- (trunk + tip) / 2
    labels$v <- root + 0.3 + text_height(labels) / 2
  }

  merge_scenes(c(inputs, list(into)), labels, arrows)
}
