# Show the result of a summarize step

Runs
[`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
on the data behind an isotib, by its row groups. The result is an isotib
with one row per group: the grouping columns, then the new summary
columns. The grouping columns keep the colours they had in the first row
of each group. The summary columns get the highlight colour.

## Usage

``` r
iso_summarize(x, ..., .groups = NULL, .gap = NULL, .fill = NULL)
```

## Arguments

- x:

  An isotib.

- ...:

  Name-value pairs passed on to
  [`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html).

- .groups:

  Grouping of the result. `"drop_last"` (the default) drops the last
  grouping variable. `"drop"` drops all of them. `"keep"` keeps all of
  them, which puts every row of the result in a group of its own.

- .gap:

  Gap between the groups of the result, in cube units. Defaults to the
  gap between row groups in `x`.

- .fill:

  Colour for the summary columns. Defaults to the highlight colour set
  in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Details

As in dplyr, the result is by default still grouped by all but the last
grouping variable. Thus a chain of summarize steps removes one grouping
variable at a time. The same gap as in the input separates the groups
that remain.

## Examples

``` r
x <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
  isotib() |>
  iso_rows(by = cyl, fill = TRUE, cols = cyl)

iso_summarize(x, mpg = mean(mpg), n = dplyr::n())


# Each summarize step drops the last grouping variable
y <- mtcars[, c("cyl", "am", "gear")] |>
  isotib() |>
  iso_rows(by = c(cyl, am, gear), gap = 0.5) |>
  iso_colour(by = cyl)

y |>
  iso_summarize(n = dplyr::n()) |>
  iso_summarize(n = sum(n))
```
