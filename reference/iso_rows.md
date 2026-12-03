# Group, separate, and colour rows

Splits the rows of an isotib into groups and controls how the groups are
told apart: by a gap between them, by colour, or both. Rows are
reordered so that each group is contiguous.

## Usage

``` r
iso_rows(x, by = NULL, groups = NULL, gap = NULL, fill = NULL, cols = NULL)
```

## Arguments

- x:

  An isotib.

- by:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns of the underlying data to group rows by.

- groups:

  Alternatively, an integer vector of group sizes that sums to the
  number of rows, or a vector with one group identifier per row.

- gap:

  Gap between row groups, in cube units. `0` removes the gap.

- fill:

  Colours for the groups. `TRUE` uses a default palette. Otherwise a
  character vector with one colour per group, or a function that takes a
  number of groups and returns that many colours.

- cols:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns that `fill` applies to. Defaults to all columns.

## Value

An isotib.

## Details

Supply at most one of `by` and `groups`. With neither, the existing row
groups are kept, so that `gap` and `fill` can be adjusted on their own.

## Examples

``` r
x <- isotib(mtcars[c(1:3, 5:7, 19:20), 1:5])

x |> iso_rows(by = cyl)

x |> iso_rows(by = cyl, fill = TRUE, cols = cyl)

x |> iso_rows(groups = c(2, 6), gap = 1)
```
