test_that("iso_project() maps the axes to the page", {
  expect_equal(iso_project(0, 0, 0), list(u = 0, v = 0))
  expect_equal(iso_project(0, 2, 0), list(u = 0, v = 2))
  expect_equal(iso_project(1, 0, 0), list(u = cos(pi / 6), v = 0.5))
  expect_equal(iso_project(0, 0, 1), list(u = -cos(pi / 6), v = 0.5))
})

test_that("cube_polygons() makes three shaded faces per cube", {
  polys <- cube_polygons(c(0, 1), c(0, 0), c("#FF0000", "#00FF00"))
  expect_length(polys$u, 24)
  expect_length(polys$v, 24)
  expect_length(polys$fill, 6)
  # Further cube (larger x) is drawn first; the front face keeps the fill
  expect_equal(polys$fill[c(3, 6)], c("#00FF00", "#FF0000"))
})

test_that("paint_order() draws back to front and bottom to top", {
  expect_equal(paint_order(c(0, 1, 0, 1), c(0, 0, 1, 1)), c(2L, 4L, 1L, 3L))
})

test_that("shade_colour() darkens, lightens, and keeps alpha", {
  expect_equal(shade_colour("#808080", 0), "#808080")
  expect_equal(shade_colour("#808080", 1), "#000000")
  expect_equal(shade_colour("#808080", -1), "#FFFFFF")
  expect_equal(shade_colour("#80808080", 0.5), "#40404080")
})

test_that("text_em_width() measures without touching the current device", {
  before <- grDevices::dev.cur()
  width <- text_em_width(c("i", "mmmm"))
  expect_equal(grDevices::dev.cur(), before)
  expect_gt(width[2], width[1])
  expect_equal(text_em_width(character()), numeric())
})

test_that("multi-line labels are as wide as their widest line", {
  one <- text_em_width(c("abc", "abcdef"))
  expect_equal(text_em_width("abc\nabcdef\nab"), one[2])
  expect_equal(text_em_width(c("abc\nabcdef", "abc")), rev(one))
  expect_equal(text_lines(c("a", "a\nb", "a\n  b\nc")), c(1, 2, 3))
})

test_that("multi-line labels are as tall as their lines", {
  texts <- text_rows(0, 0, c("a", "a\nb\nc"), hjust = 0, base_theme())
  size <- base_theme()$label_size
  expect_equal(text_height(texts), size * c(1, 1 + 2 * line_height))
  corners <- text_corners(texts[2, ])
  expect_equal(diff(range(corners$v)), size * (1 + 2 * line_height))
})

test_that("shift_scene() moves the bounding box", {
  sc <- scene(isotib_dim(2, 2))
  moved <- shift_scene(sc, du = 3, dv = -1)
  expect_equal(moved$bbox$u, sc$bbox$u + 3)
  expect_equal(moved$bbox$v, sc$bbox$v - 1)
})
