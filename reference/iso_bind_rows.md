# Show the result of binding tables by rows or by columns

`iso_bind_rows()` stacks isotibs as
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
stacks data frames, and `iso_bind_cols()` puts them side by side as
[`dplyr::bind_cols()`](https://dplyr.tidyverse.org/reference/bind_cols.html)
does. Every cell of the result keeps the colour it had in the table it
came from, so the pieces can still be told apart.

## Usage

``` r
iso_bind_rows(..., .id = NULL, .fill = NULL)

iso_bind_cols(...)
```

## Arguments

- ...:

  Isotibs to bind, or a single list of them. For `iso_bind_rows()`,
  names are used as the values of the `.id` column.

- .id:

  Name of a new column that records which input each row came from, as
  in
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html).
  `NULL` for none.

- .fill:

  Colour for the `.id` column. Defaults to the highlight colour set in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Details

`iso_bind_rows()` matches columns by name. Where a table lacks a column
that another has, its rows get `NA` in that column, and those cells are
painted with the `missing` colour set in
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
A column made by `.id` is new and is highlighted.

The result takes its theme and options from the first isotib.

## Examples

``` r
a <- isotib(data.frame(x = 1:3, y = c("a", "b", "c"))) |>
  iso_highlight(fill = "#FFFFBF")
b <- isotib(data.frame(x = 4:5, z = c(TRUE, FALSE))) |>
  iso_highlight(fill = "#FFBFFF")

iso_bind_rows(first = a, second = b, .id = "source") |>
  iso_labels(rows = FALSE)


iso_bind_cols(a, isotib(data.frame(w = c(0.1, 0.2, 0.3))))
```
