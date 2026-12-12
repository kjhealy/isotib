# Show the result of nesting or unnesting

`iso_nest()` packs rows into a list-column of tables, as
[`tidyr::nest()`](https://tidyr.tidyverse.org/reference/nest.html) does.
`iso_unnest()` unpacks a list-column back into rows, as
[`tidyr::unnest()`](https://tidyr.tidyverse.org/reference/unnest.html)
does. Both need tidyr.

## Usage

``` r
iso_nest(x, ..., .by = NULL, .key = NULL, .names_sep = NULL)

iso_unnest(x, cols, ...)
```

## Arguments

- x:

  An isotib.

- ...:

  For `iso_nest()`, the columns to nest, as name-variable pairs of the
  form `new_col = c(col1, col2)`, as in
  [`tidyr::nest()`](https://tidyr.tidyverse.org/reference/nest.html).
  For `iso_unnest()`, further arguments passed on to
  [`tidyr::unnest()`](https://tidyr.tidyverse.org/reference/unnest.html),
  such as `keep_empty` or `names_sep`.

- .by:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns to nest by. All other columns go into the nested tables. If
  you give neither `...` nor `.by`, `iso_nest()` nests by the row groups
  set with
  [`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md).

- .key, .names_sep:

  Passed on to
  [`tidyr::nest()`](https://tidyr.tidyverse.org/reference/nest.html).

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  List-columns to unnest.

## Value

An isotib.

## Details

A cell of a list-column is drawn as a pale cube. If the cell holds a
data frame, a small grid on the front of the cube shows its rows and
columns. A table with more than six rows or four columns shows the first
ones, and three dots stand for the rest. If the cell holds something
else, such as a vector or a model, a diamond marks the cube. An empty
(`NULL`) cell stays empty.

Every value keeps the colour of its source cell. After `iso_nest()`,
each square of the small grid has the colour of the cell it came from.
The key columns take the colours of the first row in each group. After
`iso_unnest()`, the values from the inner tables get their colours back.
Rows that `keep_empty = TRUE` adds get the `missing` colour set in
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Examples

``` r
df <- data.frame(
  country = rep(c("AU", "JP", "NZ"), each = 3),
  year = rep(2015:2017, 3),
  life_exp = c(82.4, 82.5, 82.6, 83.8, 84.0, 84.2, 81.4, 81.6, 81.8)
)
x <- isotib(df) |>
  iso_colour(by = country) |>
  iso_labels(rows = FALSE)

nested <- iso_nest(x, .by = country)
iso_compose(
  x,
  nested,
  iso_unnest(nested, data),
  labels = c("nest(.by = country)", "unnest(data)")
)
```
