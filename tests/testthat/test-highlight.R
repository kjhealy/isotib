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
