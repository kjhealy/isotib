# Turn an isotib into a grob

The grob scales itself to fill the viewport it is drawn in while keeping
its aspect ratio, so cubes, outlines, and labels stay in proportion at
any size. Use
[`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md) to
get that aspect ratio.

## Usage

``` r
isotib_grob(x)
```

## Arguments

- x:

  An isotib, or a composition made with
  [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md).

## Value

A grid grob.

## Examples

``` r
g <- isotib_grob(isotib_dim(3, 4))
grid::grid.newpage()
grid::grid.draw(g)
```
