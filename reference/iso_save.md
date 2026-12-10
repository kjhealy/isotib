# Save an isotib to a file

`iso_save()` calculates the height of the image from its width and the
aspect ratio of the figure. Thus the result has no surplus whitespace
and needs no cropping.

## Usage

``` r
iso_save(x, file, width = 6, height = NULL, dpi = 300, bg = "white")
```

## Arguments

- x:

  An isotib, or a composition made with
  [`iso_compose()`](https://kjhealy.github.io/isotib/reference/iso_compose.md).

- file:

  Output file, or a vector of files to write the same figure in several
  formats. The extension sets the format: `.png`, `.pdf`, or `.svg`.
  `iso_save()` writes PDFs with the Cairo device where it works, so that
  any installed font is available. Otherwise it uses the standard PDF
  device.

- width:

  Width in inches.

- height:

  Height in inches. Defaults to `width * iso_asp(x)`.

- dpi:

  Resolution for PNG output.

- bg:

  Background colour.

## Value

`file`, invisibly.

## Examples

``` r
file <- tempfile(fileext = ".png")
iso_save(isotib_dim(3, 4), file, width = 3)

files <- tempfile(fileext = c(".png", ".pdf"))
iso_save(isotib_dim(3, 4), files, width = 3)
```
