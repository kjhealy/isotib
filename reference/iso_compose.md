# Arrange isotibs side by side

Lays out several isotibs from left to right at a shared cube size, with
optional arrows between them, to show the steps of an operation.

## Usage

``` r
iso_compose(
  ...,
  arrows = TRUE,
  labels = NULL,
  gap = 2,
  align = c("center", "top", "bottom")
)
```

## Arguments

- ...:

  Isotibs, in order.

- arrows:

  Draw an arrow between neighbouring isotibs?

- labels:

  Optional character vector of labels for the steps between isotibs, one
  fewer than the number of isotibs. Drawn above the arrows.

- gap:

  Minimum space between neighbouring isotibs, in cube units. It grows
  where a label needs more room.

- align:

  Vertical alignment of the isotibs: `"center"`, `"top"`, or `"bottom"`.

## Value

An `isotib_compose` object, which is drawn when printed and can be
passed to
[`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md),
[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md),
and
[`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md).

## Examples

``` r
before <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
  isotib() |>
  iso_rows(by = cyl, fill = TRUE, cols = cyl) |>
  iso_labels(rows = FALSE)
after <- iso_summarize(before, mpg = mean(mpg))

iso_compose(before, after, labels = "summarize()")
```
