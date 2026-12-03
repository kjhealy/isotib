# Arrange isotibs side by side or stacked

Lays out several isotibs at a shared cube size, with optional arrows
between them, to show the steps of an operation. Compositions can be
nested: a composition can be a panel of another one, which makes it
possible to stack rows of steps or to place alternatives next to each
other. To send one input to several results, see
[`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md).

## Usage

``` r
iso_compose(
  ...,
  arrows = TRUE,
  labels = NULL,
  gap = 2,
  align = "center",
  direction = c("horizontal", "vertical")
)
```

## Arguments

- ...:

  Isotibs or compositions, in order.

- arrows:

  Draw an arrow between neighbouring panels?

- labels:

  Optional character vector of labels for the steps between panels, one
  fewer than the number of panels. Drawn beside the arrows.

- gap:

  Minimum space between neighbouring panels, in cube units. It grows
  where a label needs more room.

- align:

  Alignment of the panels across the direction of travel: `"center"`, or
  `"top"` or `"bottom"` for a horizontal composition, or `"left"` or
  `"right"` for a vertical one.

- direction:

  `"horizontal"` places panels from left to right; `"vertical"` stacks
  them from top to bottom.

## Value

An `isotib_compose` object, which is drawn when printed and can be
passed to
[`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md),
[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md),
[`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md),
and `iso_compose()` itself.

## Examples

``` r
before <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
  isotib() |>
  iso_rows(by = cyl, fill = TRUE, cols = cyl) |>
  iso_labels(rows = FALSE)
summarized <- iso_summarize(before, mpg = mean(mpg))
mutated <- iso_mutate(before, ratio = hp / mpg)

iso_compose(before, summarized, labels = "summarize()")


# Stack two rows of steps at one cube size
iso_compose(
  iso_compose(before, mutated, labels = "mutate()"),
  iso_compose(before, summarized, labels = "summarize()"),
  direction = "vertical",
  arrows = FALSE,
  align = "left"
)
```
