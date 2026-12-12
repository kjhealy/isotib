# Branch from one isotib to several results

Places one input on the left and several results stacked on the right,
with an elbowed arrow from the input to each result. Use it to show
different operations applied to the same table without drawing the table
more than once.

## Usage

``` r
iso_branch(from, ..., labels = NULL, label_wrap = NULL, gap = 2, spacing = 1.5)
```

## Arguments

- from:

  The input: an isotib or a composition.

- ...:

  The results: isotibs or compositions, from top to bottom.

- labels:

  Optional character vector with one label per result, drawn above the
  arrow that leads to it. A label can have several lines, separated by
  `"\n"`. The last line sits just above the arrow.

- label_wrap:

  Optional width in characters at which to wrap labels that have no
  newlines of their own. Lines break only at spaces, and each line after
  the first is indented by two spaces. A word longer than the width
  stays whole. `NULL` does not wrap.

- gap:

  Minimum length of the arrow into each result, in cube units. It grows
  where a label needs more room.

- spacing:

  Vertical space between results, in cube units.

## Value

An `isotib_compose` object. Printing the object draws it. It can also go
to
[`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md),
[`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md),
[`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md),
and
[`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md).

## Examples

``` r
before <- mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp")] |>
  isotib() |>
  iso_rows(by = cyl, fill = TRUE, cols = cyl) |>
  iso_labels(rows = FALSE)

iso_branch(
  before,
  iso_mutate(before, ratio = hp / mpg),
  iso_summarize(before, mpg = mean(mpg)),
  labels = c("mutate()", "summarize()")
)
```
