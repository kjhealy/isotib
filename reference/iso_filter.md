# Show common row and column steps

Wrappers around
[`iso_step()`](https://kjhealy.github.io/isotib/reference/iso_step.md)
for the steps that usually come between a table and its summary. They
apply
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html),
[`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html),
[`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html),
and
[`dplyr::slice()`](https://dplyr.tidyverse.org/reference/slice.html),
and remove rows with missing values as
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

  Arguments for the dplyr verb. These are conditions for `iso_filter()`,
  sort keys for `iso_arrange()`, a selection for `iso_select()`, and row
  positions for `iso_slice()`. For `iso_drop_na()`,
  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  the columns to check for missing values. With none, `iso_drop_na()`
  checks all columns.

- .dropped:

  What to do with rows that the step removes. `"remove"` leaves them
  out. `"ghost"` keeps them in place as faded cubes, to show what the
  step removed. Set how faded with `ghost` in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
  Ghost rows only appear in the picture. The next step that works on the
  data leaves them out.

## Value

An isotib.

## Details

Like dplyr, `iso_arrange()` ignores row groups when it sorts. But the
picture of a grouped table always keeps each group together, so the rows
of each group stay together in sorted order.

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
