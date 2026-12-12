# Set default appearance for new isotibs

Sets the theme values that every isotib starts with, for the rest of the
session. A set of figures can then share one look without a call to
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
for each. Values that you do not give take the package defaults.
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
still overrides them for a single isotib.

## Usage

``` r
iso_theme_set(...)
```

## Arguments

- ...:

  Named theme values, as in
  [`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Value

The previous defaults, invisibly, as a list. Use `iso_theme_set(!!!old)`
to restore them.

## Details

Each call replaces the previous defaults. It does not add to them. Call
it with no arguments to go back to the package defaults.

## Examples

``` r
old <- iso_theme_set(fill = "lightyellow", depth = 0.4)
isotib_dim(3, 4)

iso_theme_set(!!!old)
```
