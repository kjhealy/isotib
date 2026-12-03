# Show the columns an across() call works on

Highlights whole columns, as a picture of
[`dplyr::across()`](https://dplyr.tidyverse.org/reference/across.html)
or of mapping a function over columns.

## Usage

``` r
iso_across(x, cols, fill = NULL)
```

## Arguments

- x:

  An isotib.

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns to highlight.

- fill:

  Colour for the selected columns. Defaults to the highlight colour set
  in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Examples

``` r
isotib(head(iris)) |>
  iso_across(where(is.numeric))
```
