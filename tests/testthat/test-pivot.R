pivot_wide <- function() {
  df <- tibble::tibble(
    country = c("AU", "JP"),
    `2016` = c(82.5, 84.1),
    `2017` = c(82.6, NA)
  )
  isotib(df) |>
    iso_highlight(cols = `2016`, fill = "gold") |>
    iso_highlight(cols = `2017`, fill = "pink") |>
    iso_highlight(rows = 2, cols = country, fill = "green")
}

test_that("iso_pivot_longer() moves each value with its colour", {
  skip_if_not_installed("tidyr")
  out <- iso_pivot_longer(
    pivot_wide(),
    -country,
    names_to = "year",
    values_to = "le"
  )
  expect_equal(names(out$data), c("country", "year", "le"))
  expect_equal(out$fill[, 3], c("gold", "pink", "gold", "pink"))
  expect_equal(out$fill[, 1], c(rep(out$theme$fill, 2), "green", "green"))
  expect_true(all(out$fill[, 2] == out$theme$highlight))
  expect_equal(out$rows$label, c("1", "1", "2", "2"))
})

test_that("iso_pivot_longer() can colour names like their values", {
  skip_if_not_installed("tidyr")
  out <- iso_pivot_longer(pivot_wide(), -country, .names_fill = "source")
  expect_equal(out$fill[, 2], out$fill[, 3])
  expect_error(
    iso_pivot_longer(pivot_wide(), -country, .names_fill = "x"),
    ".names_fill"
  )
})

test_that("iso_pivot_longer() follows values when NAs are dropped and with .value", {
  skip_if_not_installed("tidyr")
  out <- iso_pivot_longer(pivot_wide(), -country, values_drop_na = TRUE)
  expect_equal(nrow(out$data), 3)
  expect_equal(out$fill[, 3], c("gold", "pink", "gold"))

  df <- tibble::tibble(id = 1:2, a_1 = 1:2, a_2 = 3:4, b_1 = 5:6)
  x <- isotib(df) |>
    iso_highlight(cols = starts_with("a"), fill = "gold") |>
    iso_highlight(cols = b_1, fill = "pink")
  dot <- iso_pivot_longer(x, -id, names_to = c(".value", "n"), names_sep = "_")
  expect_equal(names(dot$data), c("id", "n", "a", "b"))
  expect_true(all(dot$fill[, 3] == "gold"))
  expect_equal(
    dot$fill[, 4],
    c("pink", dot$theme$missing, "pink", dot$theme$missing)
  )
})

test_that("iso_pivot_wider() moves values back and marks absent combinations", {
  skip_if_not_installed("tidyr")
  long <- iso_pivot_longer(
    pivot_wide(),
    -country,
    names_to = "year",
    values_to = "le"
  )
  back <- iso_pivot_wider(long, names_from = year, values_from = le)
  expect_equal(back$data, pivot_wide()$data)
  expect_equal(back$fill, pivot_wide()$fill)

  part <- iso_filter(long, !(country == "JP" & year == "2016"))
  out <- iso_pivot_wider(part, names_from = year, values_from = le)
  expect_equal(out$fill[2, 2], out$theme$missing)
  expect_equal(out$fill[2, 3], "pink")
})

test_that("iso_pivot_wider() highlights values computed from several rows", {
  skip_if_not_installed("tidyr")
  df <- tibble::tibble(
    g = c("a", "a", "b"),
    name = c("x", "x", "y"),
    value = 1:3
  )
  x <- iso_highlight(isotib(df), cols = value, fill = "gold")
  out <- iso_pivot_wider(x, values_fn = sum, .fill = "blue")
  expect_equal(out$data$x, c(3L, NA))
  expect_equal(unname(out$fill[, 2]), c("blue", out$theme$missing))
  expect_equal(unname(out$fill[, 3]), c(out$theme$missing, "gold"))
})

test_that("pivots keep row groups whose columns survive", {
  skip_if_not_installed("tidyr")
  x <- iso_rows(pivot_wide(), by = country)
  out <- iso_pivot_longer(x, -country)
  expect_equal(out$by, "country")
  expect_equal(out$rows$group, c(1L, 1L, 2L, 2L))
})
