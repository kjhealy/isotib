test_that("isotib_grob() returns a grob that builds its content when drawn", {
  g <- isotib_grob(iso_labels(cars_tib()))
  expect_s3_class(g, "isotib_grob")
  with_null_device({
    built <- grid::makeContent(g)
    expect_length(built$children, 3)
    expect_s3_class(built$children[[1]], "polygon")
    expect_s3_class(built$children[[2]], "text")
  })
  expect_error(isotib_grob(mtcars), "must be an")
})

test_that("printing draws and returns the object invisibly", {
  x <- cars_tib()
  with_null_device({
    expect_invisible(print(x))
    expect_invisible(plot(x))
    expect_invisible(print(iso_compose(x, x)))
  })
})

test_that("the figure is scaled to fit and centred", {
  with_null_device({
    grid::pushViewport(grid::viewport(
      width = grid::unit(4, "inches"),
      height = grid::unit(2, "inches")
    ))
    built <- grid::makeContent(isotib_grob(isotib_dim(2, 2)))
    x <- grid::convertX(built$children[[1]]$x, "inches", valueOnly = TRUE)
    y <- grid::convertY(built$children[[1]]$y, "inches", valueOnly = TRUE)
  })
  expect_true(all(x >= 0 & x <= 4))
  expect_true(all(y >= 0 & y <= 2))
  expect_equal(mean(range(x)), 2)
  expect_equal(mean(range(y)), 1)
})

test_that("fit_scene() refits to label widths measured on the device", {
  x <- iso_compose(
    isotib_dim(2, 3) |> iso_labels(),
    isotib_dim(2, 3),
    labels = "a long label for the arrow",
    direction = "vertical"
  )
  with_null_device({
    s <- scene(x)
    fitted <- fit_scene(s, width = 3, height = 3 * iso_asp(x))
    texts <- fitted$scene$texts
    expect_equal(
      texts$width,
      device_text_width(texts, fitted$scale) / fitted$scale,
      tolerance = 0.01
    )
    corners <- text_corners(texts)
    bbox <- fitted$scene$bbox
    expect_true(all(corners$u >= bbox$u[1] & corners$u <= bbox$u[2]))
    expect_lte(diff(bbox$u) * fitted$scale, 3 + 1e-8)
    expect_lte(diff(bbox$v) * fitted$scale, 3 * iso_asp(x) + 1e-8)
  })
})

test_that("fit_scene() keeps long labels on a Cairo PDF page at any width", {
  skip_if_not(capabilities("cairo"))
  withr::defer(iso_theme_set())
  iso_theme_set(label_family = "mono", depth = 0.4)
  d <- data.frame(
    country = "a",
    year = 1,
    health_ppp = 1,
    life_exp = 1,
    region = "b"
  )
  input <- isotib(d[rep(1, 6), ]) |> iso_labels(rows = FALSE)
  result <- isotib(d) |> iso_labels(rows = FALSE)
  x <- iso_compose(
    input,
    result,
    labels = "summarize(across(everything(), n_distinct))",
    direction = "vertical",
    align = "left"
  )
  for (width in seq(2, 7, by = 0.25)) {
    height <- width * iso_asp(x)
    grDevices::cairo_pdf(withr::local_tempfile(fileext = ".pdf"), width, height)
    if (!device_scales_text(scene(x)$texts, 0.1)) {
      grDevices::dev.off()
      skip("This Cairo PDF device reports text widths that ignore font size")
    }
    fitted <- fit_scene(scene(x), width, height)
    texts <- fitted$scene$texts
    texts$width <- device_text_width(texts, fitted$scale) / fitted$scale
    grDevices::dev.off()
    corners <- text_corners(texts)
    bbox <- fitted$scene$bbox
    page_u <- width / 2 + (corners$u - mean(bbox$u)) * fitted$scale
    page_v <- height / 2 + (corners$v - mean(bbox$v)) * fitted$scale
    where <- sprintf(
      "at %g in (scale %.5f, %.2f pt; labels span %.5f to %.5f in across, %.5f to %.5f in up)",
      width,
      fitted$scale,
      max(texts$size) * fitted$scale * 72,
      min(page_u),
      max(page_u),
      min(page_v),
      max(page_v)
    )
    expect_true(
      all(page_u >= -1e-6 & page_u <= width + 1e-6),
      label = paste("labels within the page width", where)
    )
    expect_true(
      all(page_v >= -1e-6 & page_v <= height + 1e-6),
      label = paste("labels within the page height", where)
    )
  }
})

test_that("fit_scene() still fits when the usual loop does not settle", {
  # A device whose labels shrink more slowly than the font, so that each
  # refit shrinks the scale only a little
  slow <- function(texts, scale) rep(2.5 * (scale / 0.3)^0.6, nrow(texts))
  local_mocked_bindings(device_text_width = slow)
  x <- iso_compose(
    isotib_dim(2, 3),
    isotib_dim(2, 3),
    labels = "a label",
    direction = "vertical",
    align = "left"
  )
  s <- scene(x)
  fitted <- fit_scene(s, width = 3, height = 3, iterations = 2)
  texts <- fitted$scene$texts
  expect_equal(texts$width, slow(texts, fitted$scale) / fitted$scale)
  expect_equal(fitted$scene$bbox, scene_bbox(fitted$scene))
  expect_lte(diff(fitted$scene$bbox$u) * fitted$scale, 3 * (1 + 1e-8))
  expect_lte(diff(fitted$scene$bbox$v) * fitted$scale, 3 * (1 + 1e-8))
  # Close to the largest scale that fits
  expect_false(measure_at(s, fitted$scale * 1.001, 3, 3)$fits)
})

test_that("fit_scene() keeps estimated widths when the device ignores size", {
  # The Cairo devices on Windows can report one width at any font size
  local_mocked_bindings(
    device_text_width = function(texts, scale) rep(6.5, nrow(texts))
  )
  s <- scene(iso_compose(isotib_dim(2, 3), isotib_dim(2, 3), labels = "a"))
  fitted <- fit_scene(s, width = 3, height = 3)
  expect_equal(fitted$scene, s)
  expect_equal(fitted$scale, fit_scale(s$bbox, 3, 3))
})

test_that("fit_scene() leaves scenes without text alone", {
  s <- scene(isotib_dim(2, 2))
  fitted <- fit_scene(s, width = 2, height = 2)
  expect_equal(fitted$scene, s)
  expect_equal(fitted$scale, fit_scale(s$bbox, 2, 2))
})
