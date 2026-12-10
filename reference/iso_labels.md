# Add row and column labels

Labels are positioned from the layout, so they follow the cubes when
gaps are added. Label size, colour, and font are set with
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Usage

``` r
iso_labels(x, rows = TRUE, cols = TRUE, types = NULL)
```

## Arguments

- x:

  An isotib.

- rows:

  `TRUE` to show the default labels (row numbers), `FALSE` to hide them,
  a vector with one label per row, or a column of the underlying data.

- cols:

  `TRUE` to show the default labels (column names), `FALSE` to hide
  them, or a vector with one label per column.

- types:

  If `TRUE`, each column label is followed by the column's type in the
  style tibble prints it, as in `year <int>`. Types are looked up when
  the figure is drawn, so a column created by
  [`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md)
  or
  [`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
  shows its own type. `NULL` leaves the current setting.

## Value

An isotib.

## Details

`rows` is evaluated in the underlying data, so it can name a column
whose values become the row labels. A bare column name, such as
`rows = id`, also removes that column from the picture: the column is
there to identify rows, not to be drawn. To label rows from a column and
keep drawing it, use an expression such as `rows = as.character(id)`.

## Examples

``` r
x <- isotib(head(mtcars[, 1:4]))

x |> iso_labels()

x |> iso_labels(rows = FALSE)

x |> iso_labels(rows = letters[1:6], cols = c("A", "B", "C", "D"))

x |> iso_labels(types = TRUE)


df <- data.frame(id = c(3, 8, 4), x = 1:3, y = c("a", "b", "c"))
isotib(df) |> iso_labels(rows = id)
```
