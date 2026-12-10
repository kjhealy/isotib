test_that("iso_colour() colours rows by value without reordering them", {
  x <- cars_tib()
  out <- iso_colour(x, by = cyl, fill = c("red", "green", "blue"))
  expect_equal(out$data, x$data)
  expected <- c("red", "green", "blue")[match(x$data$cyl, c(4, 6, 8))]
  expect_equal(out$fill[, 1], expected)
  expect_equal(out$fill[, 4], expected)
})

test_that("iso_colour() paints only the selected columns", {
  out <- iso_colour(cars_tib(), by = cyl, cols = c(cyl, mpg))
  expect_true(all(out$fill[, 3:4] == out$theme$fill))
  expect_length(unique(out$fill[, 1]), 3)
  expect_equal(out$fill[, 1], out$fill[, 2])
})

test_that("iso_colour() takes colours named by value", {
  fill <- c("8" = "blue", "4" = "red", "6" = "green", "12" = "black")
  out <- iso_colour(cars_tib(), by = cyl, fill = fill, cols = cyl)
  expect_equal(out$fill[, 1], unname(fill[as.character(out$data$cyl)]))
  expect_error(
    iso_colour(cars_tib(), by = cyl, fill = c("4" = "red")),
    "no colour for"
  )
})

test_that("iso_colour() keeps factor colours when levels are absent", {
  df <- tibble::tibble(g = factor(c("b", "c"), levels = c("a", "b", "c")))
  out <- iso_colour(isotib(df), by = g, fill = c("red", "green", "blue"))
  expect_equal(out$fill[, 1], c("green", "blue"))
})

test_that("iso_colour() leaves NA values alone and checks `by`", {
  df <- tibble::tibble(g = c("a", NA, "b"), v = 1:3)
  out <- iso_colour(isotib(df), by = g, fill = c("red", "blue"))
  expect_equal(out$fill[, 1], c("red", out$theme$fill, "blue"))
  expect_error(iso_colour(cars_tib(), by = c(cyl, mpg)), "exactly one")
  expect_identical(iso_color, iso_colour)
})
