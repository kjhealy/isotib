# Merge several isotibs into one result

Stacks the inputs on the left and places the result on the right. An
arrow from each input joins the others and continues to the result.
`iso_merge()` is the counterpart of
[`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md).
Use it for operations that take several tables and return one, such as
[`iso_join()`](https://kjhealy.github.io/isotib/reference/iso_join.md),
[`iso_bind_rows()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md),
and
[`iso_bind_cols()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md).

## Usage

``` r
iso_merge(..., into, label = NULL, label_wrap = NULL, gap = 2, spacing = 1.5)
```

## Arguments

- ...:

  The inputs: isotibs or compositions, from top to bottom.

- into:

  The result: an isotib or a composition.

- label:

  Optional label drawn above the arrow into the result. It can have
  several lines, separated by `"\n"`. The last line sits just above the
  arrow.

- label_wrap:

  Optional width in characters at which to wrap labels that have no
  newlines of their own. Lines break only at spaces, and each line after
  the first is indented by two spaces. A word longer than the width
  stays whole. `NULL` does not wrap.

- gap:

  Minimum length of the arrow into the result, in cube units. It grows
  where the label needs more room.

- spacing:

  Vertical space between inputs, in cube units.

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
a <- isotib(data.frame(x = 1:3, y = c("a", "b", "c"))) |>
  iso_highlight(fill = "#FFFFBF")
b <- isotib(data.frame(x = 4:5, y = c("d", "e"))) |>
  iso_highlight(fill = "#FFBFFF")

iso_merge(a, b, into = iso_bind_rows(a, b), label = "bind_rows()")
```
