test_that("positions() adds gaps at group boundaries", {
  expect_equal(positions(c(1, 1, 1), 2), c(0, 1, 2))
  expect_equal(positions(c(1, 1, 2, 2, 3), 0.5), c(0, 1, 2.5, 3.5, 5))
  expect_equal(positions(1, 2), 0)
})

test_that("scene() has three faces per cell and a bounding box", {
  sc <- scene(isotib_dim(3, 4))
  expect_length(sc$polys$fill, 3 * 12)
  expect_equal(nrow(sc$texts), 0)
  expect_true(all(sc$polys$u >= sc$bbox$u[1] & sc$polys$u <= sc$bbox$u[2]))
  expect_true(all(sc$polys$v >= sc$bbox$v[1] & sc$polys$v <= sc$bbox$v[2]))
})

test_that("gaps make the scene taller and wider", {
  x <- isotib_dim(4, 4)
  plain <- scene(x)$bbox
  rows <- scene(iso_rows(x, groups = c(2, 2)))$bbox
  cols <- scene(iso_cols(x, 1:2, 3:4))$bbox
  expect_equal(diff(rows$v), diff(plain$v) + 1.5)
  expect_gt(diff(cols$u), diff(plain$u))
  expect_equal(scene(iso_rows(x, groups = c(2, 2), gap = 0))$bbox, plain)
})

test_that("labels are placed and widen the bounding box", {
  x <- isotib_dim(3, 2)
  sc <- scene(iso_labels(x))
  expect_equal(sc$texts$label, c("1", "2", "3", "A", "B"))
  expect_lt(sc$bbox$u[1], scene(x)$bbox$u[1])
  # Row labels are listed top to bottom
  expect_true(all(diff(sc$texts$v[1:3]) < 0))
})

test_that("column labels are slanted by default and can be flat", {
  x <- iso_labels(isotib_dim(3, 2), rows = FALSE)
  slanted <- scene(x)$texts
  flat <- scene(iso_theme(x, col_label_style = "flat"))$texts
  expect_equal(slanted$angle, c(-30, -30))
  expect_equal(flat$angle, c(0, 0))
  # Both are anchored near the middle of each column's back edge
  edge <- iso_project(c(0.5, 1.5), 3, 1)
  expect_lt(max(abs(slanted$u - edge$u)), 0.2)
  expect_lt(max(abs(flat$u - edge$u)), 0.2)
})

test_that("the bounding box allows for rotated text", {
  texts <- text_rows(0, 0, "mmmm", hjust = 1, default_theme(), angle = -30)
  corners <- text_corners(texts)
  expect_lt(min(corners$u), -texts$width * cos(pi / 6) + 0.01)
  expect_gt(max(corners$v), texts$width / 2)
  upright <- text_corners(text_rows(0, 0, "mmmm", hjust = 1, default_theme()))
  expect_equal(range(upright$u), c(-texts$width, 0))
  expect_equal(range(upright$v), c(-1, 1) * texts$size / 2)
})
