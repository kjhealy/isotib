# Drawing tibbles and what happens to them

``` r

library(isotib)
library(dplyr)
```

An isotib is a description of a picture: a table whose cells are cubes,
with rows and columns that can be grouped. Functions that start with
`iso_` take an isotib and return a modified one, so a figure is built up
with the pipe.

## From data to a picture

The pictures work best for a handful of rows and columns, so start from
a subset of the data.

``` r

set.seed(4)
gss <- socviz::gss_sm |>
  select(year, age, sex, degree, childs) |>
  slice_sample(n = 9)

gss |>
  isotib() |>
  iso_labels()
```

![](isotib_files/figure-html/unnamed-chunk-2-1.png)

## Separating rows

Rows are separated into groups with
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md),
or by passing a grouped data frame to
[`isotib()`](https://kjhealy.github.io/isotib/reference/isotib.md).
Groups are shown by a gap, by colour, or both. Rows are rearranged so
that the members of a group sit together.

``` r

x <- isotib(gss) |>
  iso_labels(rows = FALSE)

x |> iso_rows(by = sex)
x |> iso_rows(by = sex, gap = 0, fill = TRUE, cols = sex)
```

![](isotib_files/figure-html/unnamed-chunk-3-1.png)![](isotib_files/figure-html/unnamed-chunk-3-2.png)

## Separating columns

[`iso_cols()`](https://kjhealy.github.io/isotib/reference/iso_cols.md)
takes one tidyselect expression per group, or groups columns by their
type. Columns stay where they are; gaps open wherever neighbouring
columns are in different groups.

``` r

x |> iso_cols(by = "type", fill = TRUE)
x |> iso_cols(c(year, age), gap = 0, fill = "lightblue")
```

![](isotib_files/figure-html/unnamed-chunk-4-1.png)![](isotib_files/figure-html/unnamed-chunk-4-2.png)

## Split, apply, combine

[`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
and
[`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md)
apply the dplyr verb to the data behind the isotib, by its row groups,
and return an isotib of the result. Group colours carry through, and new
or changed columns are highlighted.

``` r

split <- isotib(gss) |>
  iso_rows(by = sex, fill = TRUE, cols = sex) |>
  iso_labels(rows = FALSE)

iso_compose(
  split,
  iso_summarize(split, age = mean(age, na.rm = TRUE), n = n()),
  labels = "summarize()"
)
```

![](isotib_files/figure-html/unnamed-chunk-5-1.png)

``` r

iso_compose(
  split,
  iso_mutate(split, age_diff = age - mean(age, na.rm = TRUE)),
  labels = "mutate()"
)
```

![](isotib_files/figure-html/unnamed-chunk-6-1.png)

## Working across columns

[`iso_across()`](https://kjhealy.github.io/isotib/reference/iso_across.md)
highlights the columns that an
[`across()`](https://dplyr.tidyverse.org/reference/across.html) call or
a `map_*()` over columns works on.

``` r

iso_compose(
  x,
  iso_across(x, where(is.numeric)),
  iso_mutate(x, across(where(is.numeric), \(v) v / max(v, na.rm = TRUE))),
  labels = c("across(where(is.numeric))", "mutate()")
)
```

![](isotib_files/figure-html/unnamed-chunk-7-1.png)

## Stacking and branching

Compositions can be panels of other compositions, and
`direction = "vertical"` stacks panels from top to bottom. Everything in
the figure is drawn at one cube size.

``` r

small <- gss |>
  slice_head(n = 5) |>
  select(sex, age, childs) |>
  isotib() |>
  iso_rows(by = sex, fill = TRUE, cols = sex) |>
  iso_labels(rows = FALSE)

mutated <- iso_mutate(small, age_diff = age - mean(age, na.rm = TRUE))
summarized <- iso_summarize(small, age = mean(age, na.rm = TRUE))

iso_compose(
  iso_compose(small, mutated, labels = "mutate()"),
  iso_compose(small, summarized, labels = "summarize()"),
  direction = "vertical",
  arrows = FALSE,
  align = "left"
)
```

![](isotib_files/figure-html/unnamed-chunk-8-1.png)

[`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md)
shows the same comparison while drawing the input once, with an arrow to
each result.

``` r

iso_branch(
  small,
  mutated,
  summarized,
  labels = c("mutate()", "summarize()")
)
```

![](isotib_files/figure-html/unnamed-chunk-9-1.png)

## Schematic tables

[`isotib_dim()`](https://kjhealy.github.io/isotib/reference/isotib_dim.md)
makes a table from dimensions alone.
[`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md)
paints any block of cells.

``` r

isotib_dim(8, 6) |>
  iso_rows(groups = c(3, 3, 2)) |>
  iso_cols(A, B:D, E:F) |>
  iso_highlight(rows = 4:6, cols = B:D) |>
  iso_labels()
```

![](isotib_files/figure-html/unnamed-chunk-10-1.png)

## Appearance and output

[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
sets colours, outline, cube depth, and label text. Sizes are relative to
a cube, so a figure looks the same at any size.

``` r

x |>
  iso_rows(by = sex, gap = 0.75) |>
  iso_theme(fill = "#F3E9D2", depth = 0.4, outline = "#5B4636", label_colour = "#5B4636")
```

![](isotib_files/figure-html/unnamed-chunk-11-1.png)

Column labels are slanted along the depth axis by default, so that each
one lines up with its own column. `col_label_style = "flat"` makes them
horizontal.

``` r

x |>
  iso_theme(col_label_style = "flat")
```

![](isotib_files/figure-html/unnamed-chunk-12-1.png)

[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md)
writes PNG, PDF, or SVG. Only the width is needed; the height follows
from the figure’s aspect ratio, available from
[`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md).
