# Show the result of a mutate step

Runs
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
on the data behind an isotib, by its row groups, and returns an isotib
of the result. Columns that are new or whose values changed get the
highlight colour. All other cells keep their appearance.

## Usage

``` r
iso_mutate(x, ..., .fill = NULL)
```

## Arguments

- x:

  An isotib.

- ...:

  Name-value pairs passed on to
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html).

- .fill:

  Colour for new and changed columns. Defaults to the highlight colour
  set in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Examples

``` r
x <- isotib(head(mtcars[, c("cyl", "mpg", "hp")]))

iso_mutate(x, ratio = hp / mpg)

iso_mutate(x, dplyr::across(c(mpg, hp), round))
```
