# Draw the tables inside list-column cells at full size

Draws an isotib with some of its list-column cells pulled out: each
chosen cell gets an arrow to a picture of the table it holds. It shows
what
[`iso_nest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
puts in each cell.

## Usage

``` r
iso_expand(
  x,
  col,
  rows = NULL,
  labels = NULL,
  scale = 1,
  direction = c("right", "below"),
  gap = 2,
  spacing = 1
)
```

## Arguments

- x:

  An isotib.

- col:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  The list-column whose cells to expand. Must select exactly one column.

- rows:

  Rows whose cells to expand. Give row positions as they appear in the
  picture, or an expression that returns a logical vector, as in
  [`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md).
  Defaults to all rows.

- labels:

  Optional character vector with one label per expanded table, drawn
  above the table, or below it for `direction = "below"`.

- scale:

  Size of the expanded tables, relative to `x`. Use a value below 1 to
  keep a figure with several expanded tables compact.

- direction:

  `"right"` puts the expanded tables in a column to the right of `x`.
  `"below"` puts them in a row under `x`. Its arrows cross the rows
  below each cell, so it suits short, wide tables best.

- gap:

  Distance from `x` to the expanded tables, in cube units.

- spacing:

  Minimum space between expanded tables, in cube units.

## Value

An `isotib_compose` object. Printing the object draws it. It can also go
to
[`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md),
[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md),
[`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md),
and
[`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md).

## Details

The expanded tables keep the colours of their cells. Each table sits
level with its row, or below its cell for `direction = "below"`, where
there is room. The tables move apart only as far as they need to. A dot
marks the cell that each arrow starts from.

Only cells that hold a data frame with at least one row and one column
can expand. `iso_expand()` skips other chosen cells, with a warning.

## Examples

``` r
df <- data.frame(
  country = rep(c("AU", "JP", "NZ"), each = 3),
  year = rep(2015:2017, 3),
  life_exp = c(82.4, 82.5, 82.6, 83.8, 84.0, 84.2, 81.4, 81.6, 81.8)
)
nested <- isotib(df) |>
  iso_colour(by = country) |>
  iso_labels(rows = FALSE) |>
  iso_nest(.by = country)

iso_expand(nested, data, rows = country != "JP")

iso_expand(nested, data, scale = 0.6, direction = "below")
```
