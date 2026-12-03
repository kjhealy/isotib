test_that("iso_rows() groups by columns and reorders rows", {
  x <- iso_rows(cars_tib(), by = cyl)
  expect_equal(x$by, "cyl")
  expect_equal(x$rows$group, c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L))
  expect_equal(x$data$cyl, c(4, 4, 4, 6, 6, 6, 8, 8))
})

test_that("iso_rows() accepts group sizes or ids", {
  expect_equal(
    iso_rows(cars_tib(), groups = c(2, 6))$rows$group,
    rep(1:2, c(2, 6))
  )
  ids <- rep(c("b", "a"), 4)
  expect_equal(
    iso_rows(cars_tib(), groups = ids)$rows$group,
    rep(1:2, each = 4)
  )
  expect_error(iso_rows(cars_tib(), groups = c(2, 2)), "sum to 8")
  expect_error(iso_rows(cars_tib(), by = cyl, groups = c(2, 6)), "only one of")
})

test_that("iso_rows() fills groups, optionally in selected columns", {
  x <- iso_rows(
    cars_tib(),
    by = cyl,
    fill = c("red", "green", "blue"),
    cols = cyl
  )
  expect_equal(x$fill[, 1], rep(c("red", "green", "blue"), c(3, 3, 2)))
  expect_true(all(x$fill[, -1] == x$theme$fill))
  expect_equal(x$row_palette, c("red", "green", "blue"))

  y <- iso_rows(cars_tib(), by = cyl, fill = TRUE)
  expect_length(unique(as.vector(y$fill)), 3)
  expect_error(
    iso_rows(cars_tib(), by = cyl, fill = c("red", "blue")),
    "one colour per group"
  )
  expect_error(iso_rows(cars_tib(), fill = "notacolour"), "valid colours")
})

test_that("iso_rows() sets the gap and keeps existing groups", {
  x <- iso_rows(iso_rows(cars_tib(), by = cyl), gap = 0.25)
  expect_equal(x$opts$row_gap, 0.25)
  expect_equal(x$by, "cyl")
  expect_error(iso_rows(cars_tib(), gap = -1), "non-negative")
})
