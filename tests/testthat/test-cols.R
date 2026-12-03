test_that("iso_cols() makes one group per selection without reordering", {
  x <- iso_cols(cars_tib(), c(mpg, wt), hp)
  expect_equal(x$cols$group, c(0L, 1L, 2L, 1L))
  expect_equal(x$cols$name, c("cyl", "mpg", "hp", "wt"))
})

test_that("iso_cols() groups by type", {
  x <- iso_cols(isotib(head(iris)), by = "type")
  expect_equal(x$cols$group, c(1L, 1L, 1L, 1L, 2L))
  expect_error(iso_cols(isotib(head(iris)), by = "name"))
  expect_error(iso_cols(cars_tib(), mpg, by = "type"), "not both")
})

test_that("iso_cols() fills only grouped columns", {
  x <- iso_cols(cars_tib(), mpg, hp, fill = c("red", "blue"))
  expect_equal(unique(x$fill[, 2]), "red")
  expect_equal(unique(x$fill[, 3]), "blue")
  expect_equal(unique(x$fill[, 1]), x$theme$fill)
  expect_error(iso_cols(cars_tib(), fill = TRUE), "no column groups")
})

test_that("iso_cols() sets the gap", {
  expect_equal(iso_cols(cars_tib(), gap = 2)$opts$col_gap, 2)
  expect_error(iso_cols(cars_tib(), nope), class = "vctrs_error_subscript_oob")
})
