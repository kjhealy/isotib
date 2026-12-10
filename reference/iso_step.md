# Show the result of any step that keeps track of rows

Applies a function that takes a data frame and returns one, such as
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
or
[`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html),
to the data behind an isotib, and returns an isotib of the result in
which every row keeps its appearance. Rows that survive the step keep
their colours and labels wherever they end up, so a row can be followed
through a sequence of steps. Columns keep their colours, groups, and
labels; columns that are new or whose values changed are highlighted, as
in
[`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md).

## Usage

``` r
iso_step(x, .f, ..., .dropped = NULL, .fill = NULL)
```

## Arguments

- x:

  An isotib.

- .f:

  A function, or a formula as in
  [`rlang::as_function()`](https://rlang.r-lib.org/reference/as_function.html),
  that takes a data frame as its first argument and returns a data
  frame.

- ...:

  Further arguments passed on to `.f`.

- .dropped:

  What to do with rows the step removes. `"remove"` leaves them out.
  `"ghost"` keeps them in place as faded cubes, to show what was taken
  away. How faded is set by `ghost` in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
  Ghost rows are only for display: the next step that works on the data
  leaves them out.

- .fill:

  Colour for new and changed columns. Defaults to the highlight colour
  set in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Details

The function is given the data grouped by the isotib's row groups, so
grouped verbs work by group, and grouping set or removed by the function
(for example with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
or
[`dplyr::ungroup()`](https://dplyr.tidyverse.org/reference/group_by.html))
becomes the row grouping of the result.

Rows are followed with a temporary column, `.isotib_row`, added to the
data before the function is called and removed afterwards. A function
that works on every column, such as
[`dplyr::distinct()`](https://dplyr.tidyverse.org/reference/distinct.html)
with no columns named, sees it too; name the columns to leave it out. If
the function drops the column and changes the number of rows, as
[`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
does, rows can't be followed: the result is drawn afresh with a warning.
Use
[`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
for summaries.

## See also

[`iso_filter()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
[`iso_arrange()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
[`iso_select()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
[`iso_slice()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
and
[`iso_drop_na()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
for the common cases.

## Examples

``` r
x <- isotib(mtcars[c(1:3, 5:7, 19:20), 1:4]) |>
  iso_colour(by = cyl, cols = cyl) |>
  iso_labels()

iso_step(x, dplyr::filter, mpg > 20)

iso_step(x, \(d) dplyr::arrange(d, desc(hp)))

iso_step(x, dplyr::filter, mpg > 20, .dropped = "ghost")
```
