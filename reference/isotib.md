# Create an isotib from a data frame

An isotib is a specification for an isometric picture of a data frame in
which every cell is a cube. Nothing is drawn until the object is
printed, turned into a grob with
[`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md),
or saved with
[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md).

## Usage

``` r
isotib(data)
```

## Arguments

- data:

  A data frame. Typically a small subset of a larger one, e.g. the
  result of
  [`dplyr::slice_sample()`](https://dplyr.tidyverse.org/reference/slice.html)
  and
  [`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html).

## Value

An `isotib` object.

## Details

If `data` is a grouped data frame, its groups become row groups: rows
are arranged so that each group is contiguous, and groups are separated
by a gap. Use
[`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
to change the gap or to colour the groups.

## Examples

``` r
isotib(head(mtcars[, 1:4]))


mtcars[c(1:3, 5:7, 19:20), 1:5] |>
  dplyr::group_by(cyl) |>
  isotib() |>
  iso_rows(fill = TRUE) |>
  iso_labels()
```
