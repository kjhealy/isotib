# Highlight cells

Paints the cells at the intersection of `rows` and `cols`. If you leave
out either one, the selection includes all rows or all columns. With
`where`, `iso_highlight()` paints only the cells in that intersection
whose values pass a test. Use this to pick out single cells, such as
missing values, across several columns at once.

## Usage

``` r
iso_highlight(x, rows = NULL, cols = NULL, fill = NULL, where = NULL)
```

## Arguments

- x:

  An isotib.

- rows:

  Rows to paint. Give row positions as they appear in the picture, or an
  expression that returns a logical vector. The expression uses the
  underlying data, as in
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html).

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns to paint.

- fill:

  A single colour, or one colour per selected row. Defaults to the
  highlight colour set in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

- where:

  Optional. A function, or a formula as in
  [`rlang::as_function()`](https://rlang.r-lib.org/reference/as_function.html),
  that applies to each selected column. It must return a logical vector
  with one value per row. `iso_highlight()` paints the cells where it
  returns `TRUE`.

## Value

An isotib.

## Examples

``` r
x <- isotib(head(mtcars[, 1:5], 8))

x |> iso_highlight(cols = c(mpg, hp))

x |> iso_highlight(rows = 2:3, fill = "steelblue")

x |> iso_highlight(rows = cyl == 6, cols = cyl)

x |> iso_highlight(cols = c(mpg, disp), where = ~ .x > 20)


df <- data.frame(a = c(1, NA, 3), b = c(NA, "y", "z"))
isotib(df) |> iso_highlight(where = is.na, fill = "firebrick")
```
