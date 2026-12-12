# Drawing tibbles and what happens to them

``` r

library(isotib)
library(dplyr)
```

An isotib is a description of a picture: a table whose cells are cubes,
with rows and columns that you can group. Functions whose names start
with `iso_` take an isotib and return a changed one. Thus you build a
figure one step at a time with the pipe.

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

To separate rows into groups, use
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md),
or give a grouped data frame to
[`isotib()`](https://kjhealy.github.io/isotib/reference/isotib.md). A
gap, a colour, or both show the groups. The rows move so that the
members of each group sit together.

``` r

x <- isotib(gss) |>
  iso_labels(rows = FALSE)

x |> iso_rows(by = sex)
x |> iso_rows(by = sex, gap = 0, fill = TRUE, cols = sex)
```

![](isotib_files/figure-html/unnamed-chunk-3-1.png)![](isotib_files/figure-html/unnamed-chunk-3-2.png)

## Colouring rows without moving them

[`iso_colour()`](https://kjhealy.github.io/isotib/reference/iso_colour.md)
paints each row by its value in one column, and leaves the rows where
they are. Use it to show the group of each row before
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
separates the groups. Use it also to keep rows recognisable through
steps that filter or reorder them. A colour vector named by value gives
each value the same colour in every table.

``` r

sex_fill <- c(Male = "#FFFFBF", Female = "#FFBFFF")

x |> iso_colour(by = sex, fill = sex_fill, cols = sex)
x |>
  iso_rows(by = sex, gap = 0.5) |>
  iso_colour(by = sex, fill = sex_fill)
```

![](isotib_files/figure-html/unnamed-chunk-4-1.png)![](isotib_files/figure-html/unnamed-chunk-4-2.png)

## Separating columns

[`iso_cols()`](https://kjhealy.github.io/isotib/reference/iso_cols.md)
takes one tidyselect expression per group, or groups columns by their
type. Columns stay where they are. A gap opens wherever two neighbouring
columns are in different groups.

``` r

x |> iso_cols(by = "type", fill = TRUE)
x |> iso_cols(c(year, age), gap = 0, fill = "lightblue")
```

![](isotib_files/figure-html/unnamed-chunk-5-1.png)![](isotib_files/figure-html/unnamed-chunk-5-2.png)

## Following rows through a pipeline

[`iso_filter()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
[`iso_arrange()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
[`iso_select()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
[`iso_slice()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
and
[`iso_drop_na()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
show the steps that usually come before grouping. Every row keeps its
colour and label in its new position, so you can follow it from one
panel to the next. With `.dropped = "ghost"`, rows that a step removes
stay in place as faded cubes.
[`iso_step()`](https://kjhealy.github.io/isotib/reference/iso_step.md)
does the same for any function that takes and returns a data frame.

``` r

tracked <- gss |>
  mutate(id = row_number()) |>
  isotib() |>
  iso_colour(by = sex, fill = sex_fill, cols = sex) |>
  iso_highlight(where = is.na, fill = "#F2A0A0") |>
  iso_labels(rows = id)

older <- iso_filter(tracked, age > 40)

iso_compose(
  tracked,
  iso_filter(tracked, age > 40, .dropped = "ghost"),
  iso_arrange(older, sex, age),
  labels = c("filter(age > 40)", "arrange(sex, age)")
)
```

![](isotib_files/figure-html/unnamed-chunk-6-1.png)

## Split, apply, combine

[`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
and
[`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md)
apply the dplyr verb to the data behind the isotib, by its row groups,
and return an isotib of the result. Group colours stay the same, and new
or changed columns get the highlight colour.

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

![](isotib_files/figure-html/unnamed-chunk-7-1.png)

``` r

iso_compose(
  split,
  iso_mutate(split, age_diff = age - mean(age, na.rm = TRUE)),
  labels = "mutate()"
)
```

![](isotib_files/figure-html/unnamed-chunk-8-1.png)

Like
[`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html),
[`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
drops the last grouping variable by default. Thus a chain of summaries
removes one grouping variable at a time. The groups that remain keep
their gaps. `.groups` changes this as it does in dplyr.

``` r

counted <- gss |>
  count(sex, degree) |>
  isotib() |>
  iso_rows(by = c(sex, degree), gap = 0.5) |>
  iso_colour(by = sex, fill = sex_fill) |>
  iso_labels(rows = FALSE)

iso_compose(
  counted,
  iso_summarize(counted, n = sum(n)),
  labels = "summarize()"
)
```

![](isotib_files/figure-html/unnamed-chunk-9-1.png)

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

![](isotib_files/figure-html/unnamed-chunk-10-1.png)

## Stacking and branching

A composition can be a panel of another composition.
`direction = "vertical"` stacks panels from top to bottom. All panels in
the figure use one cube size.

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

![](isotib_files/figure-html/unnamed-chunk-11-1.png)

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

![](isotib_files/figure-html/unnamed-chunk-12-1.png)

A step label can have several lines. Put `"\n"` between the lines. The
lines stay left-aligned and keep their leading spaces, so a label can
show code as it is written. `label_wrap` wraps labels without newlines
at a width in characters.

``` r

iso_compose(
  small,
  summarized,
  labels = "summarize(\n  age = mean(age, na.rm = TRUE)\n)",
  direction = "vertical",
  align = "left"
)
```

![](isotib_files/figure-html/unnamed-chunk-13-1.png)

## Combining and reshaping tables

[`iso_bind_rows()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md),
[`iso_bind_cols()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md),
[`iso_join()`](https://kjhealy.github.io/isotib/reference/iso_join.md),
[`iso_pivot_longer()`](https://kjhealy.github.io/isotib/reference/iso_pivot_longer.md),
and
[`iso_pivot_wider()`](https://kjhealy.github.io/isotib/reference/iso_pivot_longer.md)
take isotibs and return the picture of the result. Every cell keeps the
colour of the cell it came from, so you can trace each part of a result
back to its input. Cells the operation fills with `NA` get the theme’s
`missing` colour.
[`iso_merge()`](https://kjhealy.github.io/isotib/reference/iso_merge.md)
draws several inputs leading into one result.

``` r

people <- tibble(name = c("Ana", "Ben", "Cai", "Dee"), dept = c("A", "B", "C", "A")) |>
  isotib() |>
  iso_highlight(fill = "#FFFFBF") |>
  iso_labels(rows = FALSE)
depts <- tibble(dept = c("A", "B", "D"), floor = c(1, 2, 4)) |>
  isotib() |>
  iso_highlight(fill = "#FFBFFF") |>
  iso_labels(rows = FALSE)

iso_merge(
  people,
  depts,
  into = iso_join(people, depts, by = "dept", type = "full"),
  label = "full_join()"
)
```

![](isotib_files/figure-html/unnamed-chunk-14-1.png)

Each value moves with its colour when you pivot, so you can follow a
value from the wide table to the long table and back.

``` r

wide <- tibble(country = c("Australia", "Japan"), `2016` = c(82.5, 84.1), `2017` = c(82.6, 84.2)) |>
  isotib() |>
  iso_highlight(cols = `2016`, fill = "#FFFFBF") |>
  iso_highlight(cols = `2017`, fill = "#FFBFFF") |>
  iso_labels(rows = FALSE)
long <- iso_pivot_longer(wide, -country, names_to = "year", values_to = "life_exp")

iso_compose(
  wide,
  long,
  iso_pivot_wider(long, names_from = year, values_from = life_exp),
  labels = c("pivot_longer()", "pivot_wider()")
)
```

![](isotib_files/figure-html/unnamed-chunk-15-1.png)

## Nested tables and list-columns

A cell of a list-column is drawn as a pale cube. If the cell holds a
data frame, a small grid on its front shows the rows and columns of that
table. If the cell holds something else, such as a model, a diamond
marks it.
[`iso_nest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
and
[`iso_unnest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
keep the colour of every value, so you can see which rows go into each
nested table and where they come back.

``` r

by_sex <- small |>
  iso_rows(by = sex, fill = TRUE, cols = everything())
nested <- iso_nest(by_sex)

iso_compose(
  by_sex,
  nested,
  iso_mutate(nested, model = lapply(data, \(d) lm(childs ~ age, data = d))),
  labels = c("nest()", "mutate(model = ...)")
)
```

![](isotib_files/figure-html/unnamed-chunk-16-1.png)

Without `.by` or columns to nest,
[`iso_nest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
nests by the row groups set with
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md).

[`iso_expand()`](https://kjhealy.github.io/isotib/reference/iso_expand.md)
draws the tables inside chosen cells at full size, with an arrow from
each cell to its table. Use `scale` to draw them smaller, and
`direction = "below"` to put them in a row under the table.

``` r

iso_expand(nested, data, scale = 0.7, labels = c("Male", "Female"))
```

![](isotib_files/figure-html/unnamed-chunk-17-1.png)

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

![](isotib_files/figure-html/unnamed-chunk-18-1.png)

## Picking out cells

[`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md)
paints a block of rows and columns. With `where`, it paints only the
cells in that block whose values pass a test, such as the missing ones.

``` r

gss |>
  mutate(id = row_number(), childs = if_else(age > 50, NA, childs)) |>
  isotib() |>
  iso_highlight(where = is.na, fill = "#F2A0A0") |>
  iso_labels(rows = id, types = TRUE)
```

![](isotib_files/figure-html/unnamed-chunk-19-1.png)

`types = TRUE` adds each column’s type to its label. A column named in
`rows` supplies the row labels, and
[`iso_labels()`](https://kjhealy.github.io/isotib/reference/iso_labels.md)
removes it from the picture.

## Appearance and output

[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
sets colours, outline, cube depth, and label text. Sizes are relative to
a cube, so a figure looks the same at any size.

``` r

x |>
  iso_rows(by = sex, gap = 0.75) |>
  iso_theme(fill = "#F3E9D2", depth = 0.4, outline = "#5B4636", label_colour = "#5B4636")
```

![](isotib_files/figure-html/unnamed-chunk-20-1.png)

By default, column labels slant along the depth axis, so that each label
lines up with its column. `col_label_style = "flat"` makes them
horizontal.

``` r

x |>
  iso_theme(col_label_style = "flat")
```

![](isotib_files/figure-html/unnamed-chunk-21-1.png)

[`iso_theme_set()`](https://kjhealy.github.io/isotib/reference/iso_theme_set.md)
gives the same starting theme to every isotib that you make after the
call. Thus a set of figures can share one look without a call to
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
for each.

``` r

iso_theme_set(fill = "#EBEBEB", highlight = "#7FCAFF", depth = 0.4)
```

[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md)
writes PNG, PDF, or SVG, to one file or to several at once. Give only
the width.
[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md)
calculates the height from the aspect ratio of the figure, which
[`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md)
also returns.
