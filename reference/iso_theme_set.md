# Set default appearance for new isotibs

Sets theme values that every isotib created afterwards in the session
starts with, so that a set of figures can share one look without calling
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md)
on each. Values not given take the package defaults.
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

The previous defaults, invisibly, as a list that can be spliced back in
with `iso_theme_set(!!!old)`.

## Details

Each call replaces the previous defaults; it does not add to them. Call
it with no arguments to go back to the package defaults.

## Examples

``` r
old <- iso_theme_set(fill = "lightyellow", depth = 0.4)
isotib_dim(3, 4)

iso_theme_set(!!!old)
```
