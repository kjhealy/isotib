test_that("isotib() records rows, columns, and types", {
  x <- isotib(head(iris, 4))
  expect_s3_class(x, "isotib")
  expect_true(is_isotib(x))
  expect_equal(nrow(x$rows), 4)
  expect_equal(x$cols$name, names(iris))
  expect_equal(x$cols$type, c(rep("dbl", 4), "fct"))
  expect_equal(dim(x$fill), c(4L, 5L))
})

test_that("isotib() turns dplyr groups into contiguous row groups", {
  x <- isotib(dplyr::group_by(mtcars[1:8, 1:3], cyl))
  expect_equal(x$by, "cyl")
  expect_false(is.unsorted(x$rows$group))
  expect_equal(x$data$cyl, sort(mtcars$cyl[1:8]))
  expect_equal(x$rows$label, as.character(1:8))
})

test_that("isotib() rejects bad input", {
  expect_error(isotib(1:3), "must be a data frame")
  expect_error(isotib(mtcars[0, ]), "at least one row")
  expect_warning(isotib_dim(60, 60), "a lot of cubes")
})

test_that("isotib_dim() builds an abstract table", {
  x <- isotib_dim(3, 2)
  expect_equal(x$cols$name, c("A", "B"))
  expect_equal(dim(x$fill), c(3L, 2L))
  expect_equal(
    isotib_dim(2, 2, col_names = c("id", "y"))$cols$name,
    c("id", "y")
  )
  expect_error(isotib_dim(0, 2), "positive whole number")
  expect_error(isotib_dim(2, 2, col_names = "a"), "length 2")
})
