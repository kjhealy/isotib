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

test_that("iso_labels() takes row labels from a column and drops it", {
  df <- tibble::tibble(id = c(3, 8, 4), x = 1:3, y = c("a", "b", "c"))
  out <- iso_labels(isotib(df), rows = id)
  expect_equal(out$rows$label, c("3", "8", "4"))
  expect_equal(out$cols$name, c("x", "y"))
  expect_equal(ncol(out$fill), 2)
  expect_true(out$opts$row_labels)

  kept <- iso_labels(isotib(df), rows = as.character(id))
  expect_equal(kept$rows$label, c("3", "8", "4"))
  expect_equal(kept$cols$name, c("id", "x", "y"))
  expect_error(
    iso_labels(isotib(df["id"]), rows = id),
    "only column"
  )
})

test_that("iso_labels() row labels from a column follow row groups", {
  df <- tibble::tibble(id = 1:4, g = c("b", "a", "b", "a"))
  out <- isotib(df) |>
    iso_rows(by = g) |>
    iso_labels(rows = id)
  expect_equal(out$rows$label, c("2", "4", "1", "3"))
  expect_equal(out$by, "g")
})

test_that("iso_labels() appends column types on request", {
  x <- iso_labels(cars_tib(), types = TRUE)
  expect_true(x$opts$col_types)
  expect_equal(col_label_strings(x)[1], "cyl <dbl>")
  expect_true(iso_labels(x)$opts$col_types)
  expect_false(iso_labels(x, types = FALSE)$opts$col_types)
  expect_error(iso_labels(x, types = "yes"), "types")

  y <- iso_mutate(x, n = dplyr::n())
  expect_equal(col_label_strings(y)[5], "n <int>")
})
