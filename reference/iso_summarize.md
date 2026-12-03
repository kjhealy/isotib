# Show the result of a summarize step

Runs
[`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
on the data behind an isotib, by its row groups, and returns an isotib
of the result: one row per group, with the grouping columns followed by
the new summary columns. Group colours set with
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
carry over to the grouping columns, and the summary columns are
highlighted.

## Usage

``` r
iso_summarize(x, ..., .gap = 0, .fill = NULL)

iso_summarise(x, ..., .gap = 0, .fill = NULL)
```

## Arguments

- x:

  An isotib.

- ...:

  Name-value pairs passed on to
  [`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html).

- .gap:

  Gap between the rows of the result, in cube units.

- .fill:

  Colour for the summary columns. Defaults to the highlight colour set
  in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Examples

``` r
x <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
  isotib() |>
  iso_rows(by = cyl, fill = TRUE, cols = cyl)

iso_summarize(x, mpg = mean(mpg), n = dplyr::n())
```
