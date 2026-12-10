bind_pieces <- function() {
  list(
    a = isotib(tibble::tibble(x = 1:3, y = c("a", "b", "c"))) |>
      iso_highlight(fill = "gold"),
    b = isotib(tibble::tibble(x = 4:5, z = c(TRUE, FALSE))) |>
      iso_highlight(fill = "pink")
  )
}

test_that("iso_bind_rows() keeps each cell's colour and marks gaps", {
  p <- bind_pieces()
  out <- iso_bind_rows(p$a, p$b)
  expect_equal(names(out$data), c("x", "y", "z"))
  expect_equal(out$fill[, 1], rep(c("gold", "pink"), c(3, 2)))
  expect_equal(out$fill[4:5, 2], rep(out$theme$missing, 2))
  expect_equal(out$fill[1:3, 3], rep(out$theme$missing, 3))
  expect_equal(out$rows$label, c("1", "2", "3", "1", "2"))
})

test_that("iso_bind_rows() takes a list and highlights the .id column", {
  p <- bind_pieces()
  out <- iso_bind_rows(p, .id = "src", .fill = "blue")
  expect_equal(out$data$src, rep(c("a", "b"), c(3, 2)))
  expect_true(all(out$fill[, 1] == "blue"))
  expect_error(iso_bind_rows(p$a, mtcars), "must be an")
  expect_error(iso_bind_rows(), "at least one")
})

test_that("iso_bind_rows() takes theme and options from the first input", {
  p <- bind_pieces()
  a <- iso_labels(iso_theme(p$a, depth = 0.3))
  out <- iso_bind_rows(a, p$b)
  expect_equal(out$theme$depth, 0.3)
  expect_true(out$opts$col_labels)
})

test_that("iso_bind_cols() puts tables side by side", {
  p <- bind_pieces()
  w <- isotib(tibble::tibble(w = c(0.1, 0.2, 0.3), x = 7:9))
  out <- iso_bind_cols(p$a, w)
  expect_equal(ncol(out$data), 4)
  expect_true(all(out$fill[, 1:2] == "gold"))
  expect_true(all(out$fill[, 3:4] == w$theme$fill))
  expect_error(iso_bind_cols(p$a, p$b), "same number of rows")
})

test_that("iso_bind_cols() keeps column groups apart and row groups of the first", {
  p <- bind_pieces()
  a <- iso_rows(iso_cols(p$a, y), by = y)
  w <- iso_cols(isotib(tibble::tibble(w = 1:3, v = 4:6)), v)
  out <- iso_bind_cols(a, w)
  expect_equal(out$cols$group, c(0L, 1L, 0L, 2L))
  expect_equal(out$by, "y")
})
