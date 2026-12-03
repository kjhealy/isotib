# Highlight cells

Paints the cells at the intersection of `rows` and `cols`. Leaving
either one out selects all rows or all columns.

## Usage

``` r
iso_highlight(x, rows = NULL, cols = NULL, fill = NULL)
```

## Arguments

- x:

  An isotib.

- rows:

  Rows to paint. Either row positions in the displayed order, or an
  expression evaluated in the underlying data that returns a logical
  vector, as in
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html).

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns to paint.

- fill:

  A single colour, or one colour per selected row. Defaults to the
  highlight colour set in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Examples

``` r
x <- isotib(head(mtcars[, 1:5], 8))

x |> iso_highlight(cols = c(mpg, hp))

x |> iso_highlight(rows = 2:3, fill = "steelblue")

x |> iso_highlight(rows = cyl == 6, cols = cyl)
```
