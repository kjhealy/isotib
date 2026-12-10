# Show the result of binding tables by rows or by columns

`iso_bind_rows()` stacks isotibs in the same way that
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
stacks data frames. `iso_bind_cols()` puts isotibs side by side, as
[`dplyr::bind_cols()`](https://dplyr.tidyverse.org/reference/bind_cols.html)
does. Every cell of the result keeps the colour it had in its source
table, so the pieces stay distinct.

## Usage

``` r
iso_bind_rows(..., .id = NULL, .fill = NULL)

iso_bind_cols(...)
```

## Arguments

- ...:

  Isotibs to bind, or a single list of them. For `iso_bind_rows()`, the
  names become the values of the `.id` column.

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

`iso_bind_rows()` matches columns by name. If a table does not have a
column that another table has, its rows get `NA` in that column. Those
cells get the `missing` colour set in
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
A column that `.id` makes is new, and gets the highlight colour.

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
