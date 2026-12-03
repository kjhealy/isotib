# Aspect ratio of an isotib

Returns height divided by width for the drawn figure, including labels.
Useful as the `fig.asp` chunk option in knitr and Quarto documents.

## Usage

``` r
iso_asp(x)
```

## Arguments

- x:

  An isotib, or a composition made with
  [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md).

## Value

A single number.

## Examples

``` r
iso_asp(isotib_dim(3, 4))
#> [1] 1.258243
```
