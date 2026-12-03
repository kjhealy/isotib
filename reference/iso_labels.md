# Add row and column labels

Labels are positioned from the layout, so they follow the cubes when
gaps are added. Label size, colour, and font are set with
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Usage

``` r
iso_labels(x, rows = TRUE, cols = TRUE)
```

## Arguments

- x:

  An isotib.

- rows, cols:

  `TRUE` to show the default labels (row numbers and column names),
  `FALSE` to hide them, or a character vector of labels to use instead.

## Value

An isotib.

## Examples

``` r
x <- isotib(head(mtcars[, 1:4]))

x |> iso_labels()

x |> iso_labels(rows = FALSE)

x |> iso_labels(rows = letters[1:6], cols = c("A", "B", "C", "D"))
```
