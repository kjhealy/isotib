# Package index

## Create

Make an isotib from data or from dimensions.

- [`isotib()`](https://kjhealy.github.io/isotib/reference/isotib.md) :
  Create an isotib from a data frame
- [`isotib_dim()`](https://kjhealy.github.io/isotib/reference/isotib_dim.md)
  : Create an abstract isotib from dimensions
- [`is_isotib()`](https://kjhealy.github.io/isotib/reference/is_isotib.md)
  : Test whether an object is an isotib

## Group and style

Separate rows and columns by gaps and colour, paint cells, add labels.

- [`iso_rows()`](https://kjhealy.github.io/isotib/reference/iso_rows.md)
  : Group, separate, and colour rows
- [`iso_cols()`](https://kjhealy.github.io/isotib/reference/iso_cols.md)
  : Group, separate, and colour columns
- [`iso_colour()`](https://kjhealy.github.io/isotib/reference/iso_colour.md)
  [`iso_color()`](https://kjhealy.github.io/isotib/reference/iso_colour.md)
  : Colour rows by the values of a column
- [`iso_highlight()`](https://kjhealy.github.io/isotib/reference/iso_highlight.md)
  : Highlight cells
- [`iso_labels()`](https://kjhealy.github.io/isotib/reference/iso_labels.md)
  : Add row and column labels
- [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
  : Set the appearance of an isotib
- [`iso_theme_set()`](https://kjhealy.github.io/isotib/reference/iso_theme_set.md)
  : Set default appearance for new isotibs

## Show operations

Derive the picture of a dplyr step and arrange steps side by side,
stacked, or branching.

- [`iso_step()`](https://kjhealy.github.io/isotib/reference/iso_step.md)
  : Show the result of any step that keeps track of rows
- [`iso_filter()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
  [`iso_arrange()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
  [`iso_select()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
  [`iso_slice()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
  [`iso_drop_na()`](https://kjhealy.github.io/isotib/reference/iso_filter.md)
  : Show common row and column steps
- [`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
  : Show the result of a summarize step
- [`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md)
  : Show the result of a mutate step
- [`iso_across()`](https://kjhealy.github.io/isotib/reference/iso_across.md)
  : Show the columns an across() call works on
- [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md)
  : Arrange isotibs side by side or stacked
- [`iso_branch()`](https://kjhealy.github.io/isotib/reference/iso_branch.md)
  : Branch from one isotib to several results

## Combine and reshape

Bind, join, and pivot tables, with every cell keeping the colour of the
cell it came from.

- [`iso_bind_rows()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md)
  [`iso_bind_cols()`](https://kjhealy.github.io/isotib/reference/iso_bind_rows.md)
  : Show the result of binding tables by rows or by columns
- [`iso_join()`](https://kjhealy.github.io/isotib/reference/iso_join.md)
  : Show the result of a join
- [`iso_pivot_longer()`](https://kjhealy.github.io/isotib/reference/iso_pivot_longer.md)
  [`iso_pivot_wider()`](https://kjhealy.github.io/isotib/reference/iso_pivot_longer.md)
  : Show the result of pivoting longer or wider
- [`iso_nest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
  [`iso_unnest()`](https://kjhealy.github.io/isotib/reference/iso_nest.md)
  : Show the result of nesting or unnesting
- [`iso_expand()`](https://kjhealy.github.io/isotib/reference/iso_expand.md)
  : Draw the tables inside list-column cells at full size
- [`iso_merge()`](https://kjhealy.github.io/isotib/reference/iso_merge.md)
  : Merge several isotibs into one result

## Output

Draw, save, and size figures.

- [`print(`*`<isotib>`*`)`](https://kjhealy.github.io/isotib/reference/print.isotib.md)
  [`plot(`*`<isotib>`*`)`](https://kjhealy.github.io/isotib/reference/print.isotib.md)
  [`print(`*`<isotib_compose>`*`)`](https://kjhealy.github.io/isotib/reference/print.isotib.md)
  [`plot(`*`<isotib_compose>`*`)`](https://kjhealy.github.io/isotib/reference/print.isotib.md)
  : Draw an isotib
- [`isotib_grob()`](https://kjhealy.github.io/isotib/reference/isotib_grob.md)
  : Turn an isotib into a grob
- [`iso_save()`](https://kjhealy.github.io/isotib/reference/iso_save.md)
  : Save an isotib to a file
- [`iso_asp()`](https://kjhealy.github.io/isotib/reference/iso_asp.md) :
  Aspect ratio of an isotib
