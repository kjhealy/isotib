# Add row and column labels

`iso_labels()` places labels from the layout, so they follow the cubes
when gaps change. Set label size, colour, and font with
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

  If `TRUE`, each column label shows the type of the column after its
  name, as tibble prints it: `year <int>`. `iso_labels()` gets the types
  when it draws the figure. Thus a column that
  [`iso_mutate()`](https://kjhealy.github.io/isotib/reference/iso_mutate.md)
  or
  [`iso_summarize()`](https://kjhealy.github.io/isotib/reference/iso_summarize.md)
  makes shows its own type. `NULL` keeps the current setting.

## Value

An isotib.

## Details

`iso_labels()` evaluates `rows` in the underlying data, so `rows` can
name a column whose values become the row labels. A bare column name,
such as `rows = id`, also removes that column from the picture. The
column identifies rows and does not appear as cubes. To label rows from
a column and keep the column in the picture, use an expression such as
`rows = as.character(id)`.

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
