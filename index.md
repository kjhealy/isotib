# isotib ![isotib hex logo](reference/figures/isotib.png)

isotib draws isometric pictures of tibbles in which every cell is a
cube. Rows and columns can be split into groups and told apart by gaps,
by colour, or both, which makes it possible to draw what
split-apply-combine operations do to a table. The package was inspired
by the much more general
[isocubes](https://github.com/coolbutuseless/isocubes) package, which
I’d been using to implement these diagrams for use in teaching.

## Installation

You can install the development version of isotib from
[GitHub](https://github.com/) with:

``` r

# install.packages("pak")
pak::pak("kjhealy/isotib")
```

## A tibble as cubes

[`isotib()`](https://kjhealy.github.io/isotib/reference/isotib.md) takes
a data frame, usually a small piece of a larger one. Nothing is drawn
until the object is printed.

``` r

library(isotib)
library(dplyr)

set.seed(4)
gss <- socviz::gss_sm |>
  select(year, age, sex, degree, childs) |>
  slice_sample(n = 9)

gss |>
  isotib() |>
  iso_labels()
```

![](reference/figures/README-basic-1.png)

## Groups of rows and columns

A grouped data frame becomes an isotib with row groups.
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
and
[`iso_cols()`](https://kjhealy.github.io/isotib/reference/iso_cols.md)
control the grouping and how the groups are separated.

``` r

grouped <- gss |>
  group_by(sex) |>
  isotib() |>
  iso_cols(where(is.numeric), where(is.factor), fill = TRUE) |>
  iso_rows(fill = TRUE, cols = sex) |>
  iso_labels()

grouped
```

![](reference/figures/README-groups-1.png)

## Operations

[`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
and
[`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md)
run the dplyr verb on the data behind an isotib and return the picture
of the result.
[`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md)
puts the steps side by side.

``` r

iso_compose(
  grouped,
  iso_summarize(grouped, age = mean(age, na.rm = TRUE), n = n()),
  labels = "summarize()"
)
```

![](reference/figures/README-summarize-1.png)

[`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md)
sends one table to several results.

``` r

split <- gss |>
  select(sex, age, childs) |>
  isotib() |>
  iso_rows(by = sex, fill = TRUE, cols = sex) |>
  iso_labels(rows = FALSE)

iso_branch(
  split,
  iso_mutate(split, age_diff = age - mean(age, na.rm = TRUE)),
  iso_summarize(split, age = mean(age, na.rm = TRUE)),
  labels = c("mutate()", "summarize()")
)
```

![](reference/figures/README-branch-1.png)

[`isotib_dim()`](https://kjhealy.github.io/isotib/reference/isotib_dim.md)
makes an abstract table for schematic figures.

``` r

tab <- isotib_dim(8, 5) |>
  iso_rows(groups = c(3, 3, 2), fill = TRUE, cols = A, gap = 0) |>
  iso_labels(rows = FALSE)

iso_compose(
  tab,
  iso_across(tab, B:D),
  iso_mutate(tab, F = 1),
  labels = c("across(B:D)", "mutate()")
)
```

![](reference/figures/README-schematic-1.png)

## Output

[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md)
derives the image height from its width, so saved figures need no
cropping. In knitr and Quarto documents the same thing happens
automatically.
[`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md)
returns a grid grob for use in other layouts.
