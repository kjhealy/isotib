# Show the result of any step that keeps track of rows

Applies a function to the data behind an isotib. The function must take
a data frame and return a data frame, as
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
and
[`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html)
do. The result is an isotib in which every row keeps its appearance.
Rows that stay after the step keep their colours and labels in their new
positions. Thus you can follow a row through a sequence of steps.
Columns keep their colours, groups, and labels. Columns that are new or
whose values changed get the highlight colour, as in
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

  What to do with rows that the step removes. `"remove"` leaves them
  out. `"ghost"` keeps them in place as faded cubes, to show what the
  step removed. Set how faded with `ghost` in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
  Ghost rows only appear in the picture. The next step that works on the
  data leaves them out.

- .fill:

  Colour for new and changed columns. Defaults to the highlight colour
  set in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

An isotib.

## Details

The function gets the data grouped by the row groups of the isotib, so
grouped verbs work by group. If the function sets or removes grouping,
for example with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
or
[`dplyr::ungroup()`](https://dplyr.tidyverse.org/reference/group_by.html),
that grouping becomes the row grouping of the result.

To follow rows, `iso_step()` adds a temporary column, `.isotib_row`, to
the data before it calls the function, and removes the column after. A
function that works on every column, such as
[`dplyr::distinct()`](https://dplyr.tidyverse.org/reference/distinct.html)
with no columns named, also sees this column. Name the columns to leave
it out. Some functions remove the column and change the number of rows,
as
[`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
does. Then `iso_step()` cannot follow the rows. It draws the result with
new styling and gives a warning. Use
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
