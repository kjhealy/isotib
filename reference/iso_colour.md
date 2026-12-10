# Colour rows by the values of a column

Paints each row according to its value in one column, without grouping
or reordering rows. Use it to show which group a row belongs to before
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
has separated the groups, or to keep a row's colour through a sequence
of steps that filter or reorder rows.

## Usage

``` r
iso_colour(x, by, fill = TRUE, cols = NULL)

iso_color(x, by, fill = TRUE, cols = NULL)
```

## Arguments

- x:

  An isotib.

- by:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  The column whose values set the colours. Must select exactly one
  column.

- fill:

  `TRUE` for the default palette, a character vector of colours with one
  per distinct value, a character vector named by value, or a function
  that takes a number of values and returns that many colours.

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns to paint. Defaults to all columns.

## Value

An isotib.

## Details

With an unnamed `fill`, colours are assigned to values in sorted order,
or in the order of the levels for a factor. A factor therefore keeps the
same colours when some of its levels are absent. A named `fill` maps
each value to a colour directly, which also keeps colours stable from
one table to the next. Rows whose value is `NA` are left as they are.

## Examples

``` r
x <- isotib(mtcars[c(1:3, 5:7, 19:20), 1:5])

x |> iso_colour(by = cyl)

x |> iso_colour(by = cyl, fill = c("4" = "gold", "6" = "pink", "8" = "skyblue"), cols = cyl)
```
