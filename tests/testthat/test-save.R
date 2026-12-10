test_that("iso_asp() is height over width of the scene", {
  x <- isotib_dim(3, 4)
  bbox <- scene(x)$bbox
  expect_equal(iso_asp(x), diff(bbox$v) / diff(bbox$u))
  expect_gt(iso_asp(isotib_dim(8, 2)), iso_asp(isotib_dim(2, 8)))
})

test_that("iso_save() writes files sized to the figure", {
  skip_if_not_installed("ragg")
  x <- isotib_dim(3, 4)
  file <- withr::local_tempfile(fileext = ".png")
  before <- grDevices::dev.cur()
  expect_equal(iso_save(x, file, width = 2, dpi = 100), file)
  expect_equal(grDevices::dev.cur(), before)
  expect_true(file.exists(file))
  dims <- dim(png::readPNG(file))
  expect_equal(dims[2], 200)
  expect_equal(dims[1], 200 * iso_asp(x), tolerance = 0.01)
})

test_that("iso_save() supports pdf and svg and rejects other formats", {
  x <- isotib_dim(2, 2)
  pdf_file <- withr::local_tempfile(fileext = ".pdf")
  iso_save(x, pdf_file, width = 2)
  expect_gt(file.size(pdf_file), 0)
  expect_error(iso_save(x, "figure.bmp"), "must end in")
  expect_error(iso_save(x, pdf_file, width = -1), "positive number")
})

test_that("label width follows the font family", {
  skip_if(
    systemfonts::font_info("mono")$family ==
      systemfonts::font_info("sans")$family
  )
  mono <- text_em_width(c("iiii", "mmmm"), family = "mono")
  expect_equal(mono[1], mono[2])
  sans <- text_em_width(c("iiii", "mmmm"), family = "sans")
  expect_lt(sans[1], sans[2])
})

test_that("iso_save() falls back when Cairo can't be loaded", {
  broken <- function(file, width, height, bg) {
    warning("failed to load cairo DLL")
    invisible()
  }
  local_mocked_bindings(cairo_pdf_device = broken, cairo_svg_device = broken)
  x <- isotib_dim(2, 2)
  before <- grDevices::dev.list()

  pdf_file <- withr::local_tempfile(fileext = ".pdf")
  expect_no_warning(iso_save(x, pdf_file, width = 2))
  expect_gt(file.size(pdf_file), 0)

  skip_if_not_installed("svglite")
  svg_file <- withr::local_tempfile(fileext = ".svg")
  expect_no_warning(iso_save(x, svg_file, width = 2))
  expect_gt(file.size(svg_file), 0)
  expect_equal(grDevices::dev.list(), before)
})

test_that("opens_device() reports whether a device was opened", {
  expect_false(opens_device(warning("no device")))
  expect_false(opens_device(stop("no device")))
  opened <- opens_device(grDevices::pdf(NULL))
  grDevices::dev.off()
  expect_true(opened)
})

test_that("iso_save() writes one figure to several files", {
  x <- isotib_dim(2, 2)
  files <- withr::local_tempfile(fileext = c(".png", ".pdf"))
  expect_equal(iso_save(x, files, width = 1, dpi = 50), files)
  expect_true(all(file.exists(files)))
  expect_error(iso_save(x, character()), "character vector")
})
