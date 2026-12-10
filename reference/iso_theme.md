# Set the appearance of an isotib

Arguments left as `NULL` keep their current value. Sizes are relative to
the side of a cube, so a figure looks the same at any output size.

## Usage

``` r
iso_theme(
  x,
  fill = NULL,
  highlight = NULL,
  missing = NULL,
  outline = NULL,
  outline_width = NULL,
  shade = NULL,
  depth = NULL,
  label_size = NULL,
  label_colour = NULL,
  label_family = NULL,
  ghost = NULL,
  col_label_style = NULL
)
```

## Arguments

- x:

  An isotib.

- fill:

  Base colour of cubes. Changing it recolours only the cubes that still
  have the previous base colour.

- highlight:

  Default colour for
  [`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md),
  [`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md),
  [`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md),
  and
  [`iso_across()`](https://kjhealy.github.io/isotib/reference/iso_across.md).

- missing:

  Colour for cells that a bind, join, or pivot fills with `NA` because
  no input supplied a value, as in
  [`iso_bind_rows()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md),
  [`iso_join()`](https://kjhealy.github.io/isotib/reference/iso_join.md),
  and
  [`iso_pivot_wider()`](https://kjhealy.github.io/isotib/reference/iso_pivot_longer.md).

- outline:

  Colour of cube outlines.

- outline_width:

  Width of cube outlines, as a fraction of a cube side.

- shade:

  Numeric vector of length two: how much to darken the top and the side
  face of each cube relative to its front face. Negative values lighten.

- depth:

  Thickness of the cubes, in cube units.

- label_size:

  Height of label text, as a fraction of a cube side.

- label_colour:

  Colour of label text.

- label_family:

  Font family of label text.

- ghost:

  How far ghost rows, left by
  [`iso_step()`](https://kjhealy.github.io/isotib/reference/iso_step.md)
  with `.dropped = "ghost"`, are faded towards white: a number between 0
  (not at all) and 1 (completely).

- col_label_style:

  How column labels are placed. `"slanted"` labels run out from the back
  edge of each column's top face along the depth axis. `"flat"` labels
  are horizontal and end at that edge.

## Value

An isotib.

## Examples

``` r
isotib_dim(4, 5) |>
  iso_labels() |>
  iso_theme(fill = "lightblue", depth = 0.5, label_colour = "navy")
```
