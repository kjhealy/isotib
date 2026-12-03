test_that("iso_theme() updates only what is supplied", {
  x <- iso_theme(cars_tib(), depth = 0.5, label_colour = "navy")
  expect_equal(x$theme$depth, 0.5)
  expect_equal(x$theme$label_colour, "navy")
  expect_equal(x$theme$outline, default_theme()$outline)
})

test_that("iso_theme() recolours only base-coloured cubes", {
  x <- iso_highlight(cars_tib(), cols = mpg, fill = "red")
  y <- iso_theme(x, fill = "white")
  expect_true(all(y$fill[, 2] == "red"))
  expect_true(all(y$fill[, -2] == "white"))
})

test_that("iso_theme() validates input", {
  expect_error(iso_theme(cars_tib(), outline = "notacolour"), "valid colours")
  expect_error(iso_theme(cars_tib(), depth = 0), "positive number")
  expect_error(iso_theme(cars_tib(), shade = 1), "length 2")
  expect_error(
    iso_theme(cars_tib(), col_label_style = "upside-down"),
    "col_label_style"
  )
})

test_that("resolve_palette() returns n colours", {
  expect_length(resolve_palette(TRUE, 4, row_palette), 4)
  expect_equal(resolve_palette("red", 3, row_palette), rep("red", 3))
  expect_equal(
    resolve_palette(function(n) rep("blue", n), 2, row_palette),
    c("blue", "blue")
  )
  expect_length(intersect(row_palette(3), col_palette(3)), 0)
  expect_error(resolve_palette(1, 2, row_palette), "must be")
})
