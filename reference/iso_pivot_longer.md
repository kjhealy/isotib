# Show the result of pivoting longer or wider

`iso_pivot_longer()` and `iso_pivot_wider()` reshape an isotib in the
same way that
[`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html)
and
[`tidyr::pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html)
reshape a data frame. Every value keeps the colour of its source cell.
Thus you can follow a value from its place in the wide table to its
place in the long table, and back.

## Usage

``` r
iso_pivot_longer(
  x,
  cols,
  ...,
  names_to = "name",
  values_to = "value",
  .names_fill = NULL,
  .fill = NULL
)

iso_pivot_wider(
  x,
  id_cols = NULL,
  names_from = name,
  values_from = value,
  ...,
  .fill = NULL
)
```

## Arguments

- x:

  An isotib.

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns to pivot into longer format.

- ...:

  Further arguments passed on to the tidyr function.

- names_to, values_to:

  Names of the new columns, as in
  [`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html).

- .names_fill:

  `"highlight"` or `"source"`: how to colour the cells of the `names_to`
  columns.

- .fill:

  Colour for new columns and computed cells. Defaults to the highlight
  colour set in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

- id_cols, names_from, values_from:

  Columns that identify each row, that supply the new column names, and
  that supply the values, as in
  [`tidyr::pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html).

## Value

An isotib.

## Details

In `iso_pivot_longer()`, the columns made from column names (`names_to`)
are new, and get the highlight colour. With `.names_fill = "source"`,
each of their cells takes the colour of the value it labels, so a name
and its value match.

In `iso_pivot_wider()`, some combinations of values do not occur in the
data. The cells for those combinations get `NA`, or `values_fill`, and
the `missing` colour set in
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
If `values_fn` computes a value from several rows, its cell gets the
highlight colour. Identifying columns take the colours of the first row
with each combination of their values.

The result keeps the row groups of `x` if their columns are still
present after the pivot.

## Examples

``` r
wide <- data.frame(
  country = c("AU", "JP"),
  `2016` = c(82.5, 84.1),
  `2017` = c(82.6, 84.2),
  check.names = FALSE
)
x <- isotib(wide) |>
  iso_highlight(cols = `2016`, fill = "#FFFFBF") |>
  iso_highlight(cols = `2017`, fill = "#FFBFFF") |>
  iso_labels(rows = FALSE)

long <- iso_pivot_longer(x, -country, names_to = "year", values_to = "life_exp")
long

iso_pivot_wider(long, names_from = year, values_from = life_exp)
```
