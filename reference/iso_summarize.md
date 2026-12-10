# Show the result of a summarize step

Runs
[`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
on the data behind an isotib, by its row groups, and returns an isotib
of the result: one row per group, with the grouping columns followed by
the new summary columns. The grouping columns keep the colours they had
in each group's first row, and the summary columns are highlighted.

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

  Grouping of the result: `"drop_last"` (the default) drops the last
  grouping variable, `"drop"` drops them all, and `"keep"` keeps them
  all, which puts every row of the result in a group of its own.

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
grouping variable, so a chain of summarize steps peels off one grouping
variable at a time. The groups that remain are separated by the same gap
as the input's.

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
