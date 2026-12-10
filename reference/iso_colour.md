# Colour rows by the values of a column

Paints each row according to its value in one column. It does not group
or reorder rows. Use it to show the group of each row before
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
separates the groups. Use it also to keep the colour of a row through
steps that filter or reorder rows.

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

  `TRUE` for the default palette. Otherwise, a character vector of
  colours, one per distinct value. A character vector named by value
  also works, as does a function that takes a number of values and
  returns that many colours.

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns to paint. Defaults to all columns.

## Value

An isotib.

## Details

With an unnamed `fill`, `iso_colour()` gives colours to values in sorted
order, or in the order of the levels of a factor. Thus a factor keeps
the same colours when some of its levels are absent. A named `fill` maps
each value to a colour directly. This also keeps colours stable from one
table to the next. Rows whose value is `NA` keep their current colours.

## Examples

``` r
x <- isotib(mtcars[c(1:3, 5:7, 19:20), 1:5])

x |> iso_colour(by = cyl)

x |> iso_colour(by = cyl, fill = c("4" = "gold", "6" = "pink", "8" = "skyblue"), cols = cyl)
```
