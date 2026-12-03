# Draw an isotib

Printing or plotting an isotib draws it on a new page of the current
graphics device.

## Usage

``` r
# S3 method for class 'isotib'
print(x, ...)

# S3 method for class 'isotib'
plot(x, ...)

# S3 method for class 'isotib_compose'
print(x, ...)

# S3 method for class 'isotib_compose'
plot(x, ...)
```

## Arguments

- x:

  An isotib, or a composition made with
  [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md).

- ...:

  Ignored.

## Value

`x`, invisibly.

## Examples

``` r
x <- isotib_dim(3, 4)
print(x)
```
