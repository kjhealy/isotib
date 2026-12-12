
<!-- README.md is generated from README.Rmd. Please edit that file -->

# isotib <img src="man/figures/isotib.png" align="right" width="360" alt="isotib hex logo" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/kjhealy/isotib/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kjhealy/isotib/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

isotib draws isometric pictures of tibbles in which every cell is a
cube. You can split rows and columns into groups, and show the groups
with gaps, with colour, or with both. With these, isotib can draw what
split-apply-combine operations do to a table. The much more general
[isocubes](https://github.com/coolbutuseless/isocubes) package inspired
isotib. I used isocubes to make these diagrams for teaching.

## Installation

You can install the development version of isotib from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("kjhealy/isotib")
```

## A tibble as cubes

`isotib()` takes a data frame, usually a small piece of a larger one.
isotib draws nothing until you print the object.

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

<img src="man/figures/README-basic-1.png" alt="" width="45%" />

## Groups of rows and columns

A grouped data frame becomes an isotib with row groups. `iso_rows()` and
`iso_cols()` control the grouping, and how gaps and colours show the
groups.

``` r
grouped <- gss |>
  group_by(sex) |>
  isotib() |>
  iso_cols(where(is.numeric), where(is.factor), fill = TRUE) |>
  iso_rows(fill = TRUE, cols = sex) |>
  iso_labels()

grouped
```

<img src="man/figures/README-groups-1.png" alt="" width="60%" />

## Operations

`iso_summarize()` and `iso_mutate()` run the dplyr verb on the data
behind an isotib and return the picture of the result. `iso_compose()`
puts the steps side by side.

``` r
iso_compose(
  grouped,
  iso_summarize(grouped, age = mean(age, na.rm = TRUE), n = n()),
  labels = "summarize()"
)
```

<img src="man/figures/README-summarize-1.png" alt="" width="90%" />

`iso_branch()` sends one table to several results.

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

<img src="man/figures/README-branch-1.png" alt="" width="65%" />

`isotib_dim()` makes an abstract table for schematic figures.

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

<img src="man/figures/README-schematic-1.png" alt="" width="100%" />

## Output

`iso_save()` calculates the image height from its width, so saved
figures need no cropping. knitr and Quarto documents set the figure
height in the same way, automatically. `isotib_grob()` returns a grid
grob for use in other layouts.
