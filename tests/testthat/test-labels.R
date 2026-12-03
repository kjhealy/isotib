test_that("iso_labels() toggles and replaces labels", {
  x <- cars_tib()
  expect_false(x$opts$row_labels)
  expect_false(x$opts$col_labels)

  y <- iso_labels(x, rows = FALSE)
  expect_false(y$opts$row_labels)
  expect_true(y$opts$col_labels)

  z <- iso_labels(x, rows = letters[1:8], cols = LETTERS[1:4])
  expect_equal(z$rows$label, letters[1:8])
  expect_equal(z$cols$label, LETTERS[1:4])
  expect_error(iso_labels(x, cols = "a"), "length 4")
})
