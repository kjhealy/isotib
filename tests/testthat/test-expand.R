skip_if_not_installed("tidyr")

nested_tib <- function() {
  df <- tibble::tibble(
    country = rep(c("AU", "JP", "NZ"), each = 3),
    year = rep(2015:2017, 3),
    life_exp = c(82.4, 82.5, 82.6, 83.8, 84.0, 84.2, 81.4, 81.6, 81.8)
  )
  isotib(df) |>
    iso_colour(
      by = country,
      fill = c(AU = "gold", JP = "pink", NZ = "skyblue")
    ) |>
    iso_nest(.by = country)
}

test_that("iso_expand() validates its input", {
  x <- nested_tib()
  expect_s3_class(iso_expand(x, data), c("isotib_expand", "isotib_compose"))
  expect_error(iso_expand(x, country), "list-column")
  expect_error(iso_expand(x, c(country, data)), "exactly one column")
  expect_error(iso_expand(x, data, labels = "a"), "length 3")
  expect_error(iso_expand(x, data, scale = 0), "positive number")
  expect_error(iso_expand(x, data, scale = "big"), "positive number")
  expect_error(iso_expand(mtcars, data), "must be an")
})

test_that("cells without a table are skipped with a warning", {
  x <- isotib(tibble::tibble(
    id = 1:3,
    l = list(data.frame(a = 1:2), 1:3, data.frame())
  ))
  expect_warning(out <- iso_expand(x, l), "Skipping rows 2 and 3")
  expect_equal(out$rows, 1L)
  expect_error(
    suppressWarnings(iso_expand(x, l, rows = 2)),
    "None of the chosen cells"
  )
})

test_that("expanded tables keep the colours of their cells", {
  out <- iso_expand(nested_tib(), data, rows = country != "JP")
  expect_equal(out$rows, c(1L, 3L))
  tables <- out$panels[-1]
  expect_length(tables, 2)
  expect_equal(tables[[1]]$fill, matrix("gold", 3, 2))
  expect_equal(tables[[2]]$fill, matrix("skyblue", 3, 2))
  expect_true(tables[[1]]$opts$col_labels)
  expect_false(tables[[1]]$opts$row_labels)
})

test_that("tables sit to the right, with an arrow from each cell", {
  x <- nested_tib()
  sc <- scene(iso_expand(x, data))
  outer <- scene(x)
  n_outer <- length(outer$polys$u)
  table_u <- sc$polys$u[-seq_len(n_outer + 3 * 4)]
  expect_gt(min(table_u), max(outer$bbox$u))
  expect_equal(nrow(sc$arrows), 3)
  expect_true(all(sc$arrows$head))
  expect_true(all(sc$arrows$u1 > sc$arrows$u0))

  # A single table sits level with its row
  one <- scene(iso_expand(x, data, rows = 2))
  expect_equal(one$arrows$v0, one$arrows$v1, tolerance = 1e-6)
})

test_that("tables can sit below, in a row", {
  x <- nested_tib()
  sc <- scene(iso_expand(x, data, direction = "below"))
  outer <- scene(x)
  n_outer <- length(outer$polys$u)
  table_v <- sc$polys$v[-seq_len(n_outer + 3 * 4)]
  expect_lt(max(table_v), min(outer$bbox$v))
  expect_true(all(sc$arrows$v1 < sc$arrows$v0))
  # Arrows start at different places, so none runs through another's start
  expect_length(unique(round(sc$arrows$u0, 6)), 3)
})

test_that("scale shrinks the expanded tables and labels go with them", {
  x <- nested_tib()
  full <- scene(iso_expand(x, data, rows = 1))
  half <- scene(iso_expand(x, data, rows = 1, scale = 0.5))
  n <- length(scene(x)$polys$u) + 4
  extent <- function(sc) diff(range(sc$polys$v[-seq_len(n)]))
  expect_equal(extent(half), extent(full) / 2)

  labelled <- scene(iso_expand(x, data, labels = c("AU", "JP", "NZ")))
  expect_true(all(c("AU", "JP", "NZ") %in% labelled$texts$label))
})

test_that("pack_tables() keeps scenes apart", {
  s <- scene(isotib_dim(3, 2))
  end <- function(s) c(mean(range(s$polys$u)), mean(range(s$polys$v)))
  packed <- pack_tables(list(s, s, s), c(0, 0, 0), "v", 1, end)
  boxes <- vapply(packed, function(p) p$bbox$v, numeric(2))
  expect_true(all(boxes[1, -3] - boxes[2, -1] >= 1 - 1e-9))
})

test_that("expansions draw and nest in compositions", {
  x <- nested_tib()
  e <- iso_expand(x, data, scale = 0.6)
  expect_gt(iso_asp(e), 0)
  with_null_device({
    grid::grid.draw(isotib_grob(e))
    grid::grid.draw(isotib_grob(iso_compose(x, e, direction = "vertical")))
  })
})
