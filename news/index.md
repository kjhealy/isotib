# Changelog

## isotib (development version)

- Figures no longer shrink to nothing on devices that report the same
  text width at every font size, as the Cairo devices on Windows can. On
  those devices, labels are fitted from font metrics alone. On other
  devices, labels fitted to a page now always fit, even when refitting
  does not settle.

## isotib 0.7.0

- New
  [`iso_expand()`](https://kjhealy.github.io/isotib/reference/iso_expand.md)
  draws the tables inside chosen list-column cells at full size, each
  with an arrow from its cell. The tables keep the colours of their
  cells and sit level with their rows where there is room. `scale` draws
  them smaller, `direction = "below"` puts them in a row under the
  table, and `labels` names each one.

## isotib 0.6.0

- New
  [`iso_nest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
  and
  [`iso_unnest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
  show
  [`tidyr::nest()`](https://tidyr.tidyverse.org/reference/nest.html) and
  [`tidyr::unnest()`](https://tidyr.tidyverse.org/reference/unnest.html).
  Without `.by`,
  [`iso_nest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
  nests by the row groups set with
  [`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md).
  Every value keeps the colour of its source cell, through the nest and
  back out again.

- List-columns are now drawn. A cell that holds a data frame shows a
  small grid of the table’s rows and columns on the front of a pale
  cube. Past six rows or four columns, three dots stand for the rest. A
  cell that holds anything else, such as a model, shows a diamond. The
  grid keeps the colours of the nested cells as their rows move through
  later steps, including joins, binds, and pivots. A step that changes a
  list-column resets those colours.

## isotib 0.5.0

- Step labels in
  [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md),
  [`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md),
  and
  [`iso_merge()`](https://kjhealy.github.io/isotib/reference/iso_merge.md)
  can have several lines, separated by `"\n"`. The lines are
  left-aligned and keep their leading spaces, so indented code keeps its
  shape. A label is as wide as its widest line and as tall as its lines.
  In a vertical composition the gap between panels grows to fit the
  label, and above a horizontal arrow the last line sits where a
  one-line label does.

- New `label_wrap` argument to
  [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md),
  [`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md),
  and
  [`iso_merge()`](https://kjhealy.github.io/isotib/reference/iso_merge.md)
  wraps labels that have no newlines of their own at a width in
  characters. Lines break only at spaces, and each line after the first
  is indented by two spaces.

- Fitting a figure to its labels no longer oscillates on the Cairo PDF
  device, which could leave a long label clipped at the edge of a PDF.
  The fit now only shrinks the figure, and accepts a size only when the
  labels, measured at that size, fit. Some PDFs may come out slightly
  smaller than before.

## isotib 0.4.0

- New
  [`iso_bind_rows()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md),
  [`iso_bind_cols()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md),
  [`iso_join()`](https://kjhealy.github.io/isotib/reference/iso_join.md),
  [`iso_pivot_longer()`](https://kjhealy.github.io/isotib/reference/iso_pivot_longer.md),
  and
  [`iso_pivot_wider()`](https://kjhealy.github.io/isotib/reference/iso_pivot_longer.md)
  combine and reshape isotibs. Every cell of the result keeps the colour
  of the cell it came from, and cells the operation fills with `NA` are
  painted with the new `missing` colour in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
  [`iso_join()`](https://kjhealy.github.io/isotib/reference/iso_join.md)
  covers left, inner, right, full, semi, and anti joins; the filtering
  joins can leave the rows they drop as ghosts. The pivots need tidyr.

- New
  [`iso_merge()`](https://kjhealy.github.io/isotib/reference/iso_merge.md)
  stacks several inputs on the left with arrows that converge on one
  result, the counterpart of
  [`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md)
  for joins and binds.

- Labels are now measured again on the device that draws them, at the
  size they are drawn, and the figure is refitted to those widths. The
  Cairo PDF device sets small text wider than its font metrics suggest,
  which clipped labels at the edge of some PDFs.

- New
  [`iso_step()`](https://kjhealy.github.io/isotib/reference/iso_step.md)
  applies any data frame function to an isotib and follows each row
  through it, so rows keep their colours and labels after being
  filtered, sorted, or sliced. New and changed columns are highlighted.
  With `.dropped = "ghost"`, removed rows stay in place as faded cubes;
  how faded is set by the new `ghost` setting in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).
  New
  [`iso_filter()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
  [`iso_arrange()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
  [`iso_select()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
  [`iso_slice()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
  and
  [`iso_drop_na()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
  wrap the common cases.

- New
  [`iso_colour()`](https://kjhealy.github.io/isotib/reference/iso_colour.md)
  (and
  [`iso_color()`](https://kjhealy.github.io/isotib/reference/iso_colour.md))
  paints rows by their value in one column without grouping or
  reordering them. A colour vector named by value keeps colours the same
  from one table to the next.

- [`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md)
  gains `where`, a function applied to each selected column, so that
  single cells such as missing values can be painted across several
  columns at once.

- [`iso_labels()`](https://kjhealy.github.io/isotib/reference/iso_labels.md)
  gains `types` to show each column’s type after its name, as in
  `year <int>`. `rows` can now name a column, whose values become the
  row labels; a bare column name also removes that column from the
  picture.

- [`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
  now follows
  [`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
  in dropping only the last grouping variable by default, so a chain of
  summaries peels off one grouping variable at a time. The new `.groups`
  argument changes this, and `.gap` now sets the gap between the groups
  that remain. Grouping columns keep the colours they had in the input,
  from
  [`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md),
  [`iso_colour()`](https://kjhealy.github.io/isotib/reference/iso_colour.md),
  or
  [`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md)
  alike.

- New
  [`iso_theme_set()`](https://kjhealy.github.io/isotib/reference/iso_theme_set.md)
  sets a default theme for every isotib created afterwards in the
  session.

- [`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md)
  accepts several files, to write one figure in several formats.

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
