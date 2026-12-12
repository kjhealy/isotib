#' Branch from one isotib to several results
#'
#' Places one input on the left and several results stacked on the right,
#' with an elbowed arrow from the input to each result. Use it to show
#' different operations applied to the same table without drawing the table
#' more than once.
#'
#' @param from The input: an isotib or a composition.
#' @param ... The results: isotibs or compositions, from top to bottom.
#' @param labels Optional character vector with one label per result, drawn
#'   above the arrow that leads to it. A label can have several lines,
#'   separated by `"\n"`. The last line sits just above the arrow.
#' @inheritParams iso_compose
#' @param gap Minimum length of the arrow into each result, in cube units. It
#'   grows where a label needs more room.
#' @param spacing Vertical space between results, in cube units.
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
#'
#' iso_branch(
#'   before,
#'   iso_mutate(before, ratio = hp / mpg),
#'   iso_summarize(before, mpg = mean(mpg)),
#'   labels = c("mutate()", "summarize()")
#' )
iso_branch <- function(
  from,
  ...,
  labels = NULL,
  label_wrap = NULL,
  gap = 2,
  spacing = 1.5
) {
  check_drawable(from)
  results <- list(...)
  if (length(results) == 0) {
    cli::cli_abort("{.arg ...} must contain at least one isotib to branch to.")
  }
  for (i in seq_along(results)) {
    check_drawable(results[[i]], arg = paste0("..", i))
  }
  n <- length(results)
  if (!is.null(labels) && !(is.character(labels) && length(labels) == n)) {
    cli::cli_abort(
      "{.arg labels} must be a character vector of length {n}, one per result."
    )
  }

  structure(
    list(
      panels = c(list(from), results),
      labels = wrap_labels(labels, label_wrap),
      gap = check_gap(gap),
      spacing = check_gap(spacing)
    ),
    class = c("isotib_branch", "isotib_compose")
  )
}

#' @export
scene.isotib_branch <- function(x, ...) {
  theme <- first_theme(x)
  inset <- 0.4
  stem <- 0.8

  from <- scene(x$panels[[1]])
  results <- lapply(x$panels[-1], scene)
  n <- length(results)
  labels <- text_rows(0, 0, x$labels %||% character(), hjust = 0.5, theme)
  arm <- max(x$gap, labels$width + 2 * inset)

  # Stack the results, then centre the stack on the input, to its right
  results <- place_panels(results, rep(x$spacing, n - 1), "left", FALSE)
  stack_v <- range(unlist(lapply(results, function(s) s$bbox$v)))
  trunk <- from$bbox$u[2] + inset + stem
  results <- lapply(
    results,
    shift_scene,
    du = trunk + arm,
    dv = mean(from$bbox$v) - mean(stack_v)
  )

  root <- mean(from$bbox$v)
  ends <- vapply(results, function(s) mean(s$bbox$v), numeric(1))
  tip <- trunk + arm - inset
  arrows <- data.frame(
    u0 = c(from$bbox$u[2] + inset, trunk, rep(trunk, n)),
    v0 = c(root, min(ends, root), ends),
    u1 = c(trunk, trunk, rep(tip, n)),
    v1 = c(root, max(ends, root), ends),
    head = c(FALSE, FALSE, rep(TRUE, n)),
    colour = theme$label_colour,
    lwd = theme$outline_width * 1.5
  )
  if (nrow(labels) > 0) {
    labels$u <- (trunk + tip) / 2
    labels$v <- ends + 0.3 + text_height(labels) / 2
  }

  merge_scenes(c(list(from), results), labels, arrows)
}
