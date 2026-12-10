# Show the result of a join

Joins two isotibs as the dplyr join functions join data frames, and
returns an isotib of the result in which every cell keeps the colour it
had in the table it came from. Columns from `x` look as they did in `x`,
row by row, and columns from `y` look as they did in the row of `y` that
matched. Cells that the join fills with `NA`, because a row had no
match, are painted with the `missing` colour set in
[`iso_theme()`](https://kjhealy.github.io/isotib/reference/iso_theme.md).

## Usage

``` r
iso_join(
  x,
  y,
  by = NULL,
  type = c("left", "inner", "right", "full", "semi", "anti"),
  ...,
  .key_fill = NULL,
  .dropped = NULL
)
```

## Arguments

- x, y:

  Isotibs to join. The result takes its theme and options from `x`.

- by:

  The columns to join by, as in
  [`dplyr::left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html):
  a character vector, a named character vector for keys with different
  names, or
  [`dplyr::join_by()`](https://dplyr.tidyverse.org/reference/join_by.html).
  `NULL` joins by all columns with the same name.

- type:

  The kind of join: `"left"`, `"inner"`, `"right"`, `"full"`, `"semi"`,
  or `"anti"`.

- ...:

  Further arguments passed on to the dplyr join function, such as
  `suffix` or `relationship`.

- .key_fill:

  Optional colour for the key columns of the result.

- .dropped:

  For `"semi"` and `"anti"` joins, what to do with the rows of `x` the
  join drops, as in
  [`iso_step()`](https://kjhealy.github.io/isotib/reference/iso_step.md).

## Value

An isotib.

## Details

Key columns take their colours from `x`, or from `y` for rows that only
`y` supplies, as in a full or right join. Use `.key_fill` to paint them
instead.

Filtering joins (`"semi"` and `"anti"`) keep only columns from `x`. They
work like
[`iso_filter()`](https://kjhealy.github.io/isotib/reference/iso_filter.md),
and can show the rows they drop as ghosts.

Mutating joins keep the row groups of `x`, as dplyr does.

## Examples

``` r
people <- data.frame(name = c("Ana", "Ben", "Cai"), dept = c("A", "B", "C"))
depts <- data.frame(dept = c("A", "B", "D"), floor = c(1, 2, 4))

x <- isotib(people) |>
  iso_highlight(fill = "#FFFFBF") |>
  iso_labels(rows = FALSE)
y <- isotib(depts) |>
  iso_highlight(fill = "#FFBFFF") |>
  iso_labels(rows = FALSE)

iso_join(x, y, by = "dept")

iso_join(x, y, by = "dept", type = "full")

iso_join(x, y, by = "dept", type = "anti", .dropped = "ghost")
```
