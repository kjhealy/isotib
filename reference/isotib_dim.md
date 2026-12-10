# Create an abstract isotib from dimensions

Makes an isotib that stands for a generic table with `n_rows` rows and
`n_cols` columns. Use it for schematic figures that do not come from
real data.

## Usage

``` r
isotib_dim(n_rows, n_cols, col_names = NULL)
```

## Arguments

- n_rows, n_cols:

  Number of rows and columns.

- col_names:

  Optional character vector of column names. Defaults to capital
  letters.

## Value

An `isotib` object.

## Examples

``` r
isotib_dim(10, 6) |>
  iso_rows(groups = c(3, 4, 3), fill = TRUE, cols = 1) |>
  iso_cols(2:4, 5:6) |>
  iso_labels()
```
