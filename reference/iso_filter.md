# Show common row and column steps

Wrappers around
[`iso_step()`](https://kjhealy.github.io/isotib/reference/iso_step.md)
for the steps that most often come between a table and its summary:
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html),
[`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html),
[`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html),
[`dplyr::slice()`](https://dplyr.tidyverse.org/reference/slice.html),
and dropping rows with missing values, as
[`tidyr::drop_na()`](https://tidyr.tidyverse.org/reference/drop_na.html)
does. Rows keep their colours and labels through each step.

## Usage

``` r
iso_filter(x, ..., .dropped = NULL)

iso_arrange(x, ...)

iso_select(x, ...)

iso_slice(x, ..., .dropped = NULL)

iso_drop_na(x, ..., .dropped = NULL)
```

## Arguments

- x:

  An isotib.

- ...:

  Arguments passed on to the dplyr verb: conditions for `iso_filter()`,
  sort keys for `iso_arrange()`, a selection for `iso_select()`, and row
  positions for `iso_slice()`. For `iso_drop_na()`,
  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  columns to look for missing values in; with none, all columns are
  checked.

- .dropped:

  What to do with rows the step removes. `"remove"` leaves them out.
  `"ghost"` keeps them in place as faded cubes, to show what was taken
  away. How faded is set by `ghost` in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
  Ghost rows are only for display: the next step that works on the data
  leaves them out.

## Value

An isotib.

## Details

`iso_arrange()` follows dplyr in ignoring row groups when sorting, but
the picture of a grouped table always keeps each group together, so rows
are sorted within their groups.

## Examples

``` r
df <- data.frame(
  id = 1:6,
  country = c("FR", "US", "BR", "FR", "US", "FR"),
  spend = c(1100, NA, 500, 1200, 1800, 600)
)
x <- isotib(df) |>
  iso_colour(by = country, cols = country) |>
  iso_labels(rows = id)

iso_compose(
  x,
  iso_filter(x, country != "BR", .dropped = "ghost"),
  iso_drop_na(iso_filter(x, country != "BR")),
  labels = c("filter()", "drop_na()")
)


iso_arrange(x, country)

iso_select(x, country, spend)

iso_slice(x, 1:3)
```
