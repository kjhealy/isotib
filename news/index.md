# Changelog

## isotib 0.3.0

- New
  [`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md)
  places one input on the left and several results stacked on the right,
  with an elbowed arrow to each, to show different operations applied to
  the same table.

- [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md)
  gains a `direction` argument for stacking panels vertically, and
  accepts compositions as panels, so that rows of steps can be stacked
  or alternatives placed side by side at one cube size.

- Label widths are now measured with systemfonts, so labels in any
  installed font are sized correctly and are no longer clipped at the
  edge of the figure.

- [`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md)
  writes PDFs with the Cairo device where it works, so that any
  installed font can be used. Where Cairo can’t be loaded, as on macOS
  without XQuartz, PDFs fall back to the standard device and SVGs to
  svglite.

- isotib has been rewritten from scratch. The previous functions
  (`draw_column()`, `draw_row()`, `make_wall()`, `paint_x()`,
  `delete_x()`, and so on), together with the vendored isocubes,
  heightmap, and signed distance field code, have been removed.

- New [`isotib()`](https://kjhealy.github.io/isotib/reference/isotib.md)
  and
  [`isotib_dim()`](https://kjhealy.github.io/isotib/reference/isotib_dim.md)
  create a specification of an isometric picture from a data frame or
  from dimensions. Nothing is drawn until the object is printed. Grouped
  data frames become row groups automatically.

- New
  [`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
  and
  [`iso_cols()`](https://kjhealy.github.io/isotib/reference/iso_cols.md)
  split rows and columns into groups and separate them by gaps, by
  colour, or both. Columns can be grouped with tidyselect or by type.

- New
  [`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md),
  [`iso_labels()`](https://kjhealy.github.io/isotib/reference/iso_labels.md),
  and
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
  paint cells, add row and column labels that follow the layout, and
  control appearance. Column labels are slanted along the depth axis by
  default; `iso_theme(col_label_style = "flat")` makes them horizontal.

- New
  [`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md),
  [`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md),
  and
  [`iso_across()`](https://kjhealy.github.io/isotib/reference/iso_across.md)
  derive the picture of a dplyr step from the picture of its input, and
  [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md)
  arranges the steps side by side with arrows.

- New
  [`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md),
  [`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md),
  and
  [`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md)
  handle output. Figures scale to fit their device and are saved without
  surplus whitespace. In knitr and Quarto documents, figure height is
  set automatically.
