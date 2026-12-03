# Group, separate, and colour columns

Splits the columns of an isotib into groups and controls how the groups
are told apart: by a gap between them, by colour, or both. Columns are
never reordered; a gap appears wherever two neighbouring columns belong
to different groups.

## Usage

``` r
iso_cols(x, ..., by = NULL, gap = NULL, fill = NULL)
```

## Arguments

- x:

  An isotib.

- ...:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  One selection per group, e.g. `where(is.numeric)` or `c(sex, degree)`.
  Columns not selected form a remainder group that `fill` does not
  touch.

- by:

  Use `"type"` to group columns by their type instead of by selections.

- gap:

  Gap between column groups, in cube units. `0` removes the gap.

- fill:

  Colours for the groups. `TRUE` uses a default palette. Otherwise a
  character vector with one colour per group, or a function that takes a
  number of groups and returns that many colours.

## Value

An isotib.

## Details

With no selections and no `by`, the existing column groups are kept, so
that `gap` and `fill` can be adjusted on their own.

## Examples

``` r
x <- isotib(head(iris))

x |> iso_cols(where(is.numeric))

x |> iso_cols(starts_with("Sepal"), starts_with("Petal"), fill = TRUE)

x |> iso_cols(by = "type", fill = TRUE, gap = 1)
```
