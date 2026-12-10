test_that("iso_highlight() paints the intersection of rows and columns", {
  x <- iso_highlight(cars_tib(), rows = 2:3, cols = c(mpg, hp), fill = "red")
  expect_equal(sum(x$fill == "red"), 4)
  expect_true(all(x$fill[2:3, 2:3] == "red"))
})

test_that("iso_highlight() defaults to everything and the theme colour", {
  x <- iso_highlight(cars_tib(), cols = wt)
  expect_true(all(x$fill[, 4] == x$theme$highlight))
  expect_true(all(iso_highlight(cars_tib(), fill = "red")$fill == "red"))
})

test_that("iso_highlight() takes a logical expression for rows", {
  x <- iso_highlight(cars_tib(), rows = cyl == 4, cols = cyl, fill = "red")
  expect_equal(which(x$fill[, 1] == "red"), which(x$data$cyl == 4))
  expect_error(iso_highlight(cars_tib(), rows = 99), "between 1 and 8")
  expect_error(
    iso_highlight(cars_tib(), rows = 1:2, fill = rep("red", 3)),
    "one colour per selected row"
  )
})

test_that("iso_highlight() paints single cells with `where`", {
  df <- tibble::tibble(a = c(1, NA, 3), b = c(NA, "y", "z"), c = 1:3)
  out <- iso_highlight(isotib(df), where = is.na, fill = "red")
  expect_equal(which(out$fill == "red"), which(is.na(as.matrix(df))))

  out <- iso_highlight(isotib(df), cols = c, where = ~ .x > 1, fill = "red")
  expect_equal(out$fill[, 3] == "red", c(FALSE, TRUE, TRUE))
  expect_true(all(out$fill[, 1:2] == out$theme$fill))

  out <- iso_highlight(isotib(df), rows = 1:2, where = is.na, fill = "red")
  expect_equal(sum(out$fill == "red"), 2)
  expect_error(
    iso_highlight(isotib(df), where = \(x) TRUE),
    "one value per row"
  )
})
