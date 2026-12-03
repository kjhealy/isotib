test_that("figures are numbered within a chunk label", {
  label <- "test-knit-counter"
  first <- next_figure_number(label)
  expect_equal(next_figure_number(label), first + 1L)
})

test_that("knit_print() saves a figure sized to the isotib", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("png")
  dir <- withr::local_tempdir()
  x <- isotib_dim(3, 4)
  options <- list(
    label = "test-knit-print",
    fig.path = file.path(dir, "fig-"),
    fig.width = 2,
    dpi = 100
  )
  out <- knit_print.isotib(x, options)
  file <- list.files(dir, pattern = "[.]png$", full.names = TRUE)
  expect_length(file, 1)
  dims <- dim(png::readPNG(file))
  expect_equal(dims[2], 200)
  expect_equal(dims[1], 200 * iso_asp(x), tolerance = 0.01)
})
