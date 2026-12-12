test_that("iso_compose() validates its input", {
  x <- isotib_dim(2, 2)
  expect_s3_class(iso_compose(x, x), "isotib_compose")
  expect_error(iso_compose(), "at least one isotib")
  expect_error(iso_compose(x, mtcars), "must be an")
  expect_error(iso_compose(x, x, labels = c("a", "b")), "length 1")
  expect_error(iso_compose(x, x, arrows = "yes"), "TRUE")
  expect_error(iso_compose(x, x, align = "middle"))
})

test_that("panels sit side by side with arrows and labels between", {
  x <- isotib_dim(2, 2)
  one <- scene(x)
  sc <- scene(iso_compose(x, x, x, labels = c("first", "second")))
  expect_length(sc$polys$fill, 3 * length(one$polys$fill))
  expect_equal(nrow(sc$arrows), 2)
  expect_equal(sc$texts$label, c("first", "second"))
  expect_true(all(sc$arrows$u1 > sc$arrows$u0))
  expect_gte(diff(sc$bbox$u), 3 * diff(one$bbox$u) + 2 * 2 - 0.5)
})

test_that("arrows can be dropped and the gap grows for long labels", {
  x <- isotib_dim(2, 2)
  expect_equal(nrow(scene(iso_compose(x, x, arrows = FALSE))$arrows), 0)
  short <- scene(iso_compose(x, x, labels = "a"))
  long <- scene(iso_compose(x, x, labels = "a much longer label for the step"))
  expect_gt(diff(long$bbox$u), diff(short$bbox$u))
})

test_that("alignment changes vertical placement", {
  a <- isotib_dim(6, 2)
  b <- isotib_dim(2, 2)
  top <- scene(iso_compose(a, b, align = "top"))
  bottom <- scene(iso_compose(a, b, align = "bottom"))
  expect_equal(diff(top$bbox$v), diff(bottom$bbox$v))
  expect_false(isTRUE(all.equal(top$polys$v, bottom$polys$v)))
  expect_equal(iso_asp(iso_compose(a)), iso_asp(a))
})

test_that("panels can be stacked vertically with downward arrows", {
  x <- isotib_dim(2, 2)
  one <- scene(x)
  sc <- scene(iso_compose(x, x, labels = "then", direction = "vertical"))
  expect_equal(nrow(sc$arrows), 1)
  expect_equal(sc$arrows$u0, sc$arrows$u1)
  expect_lt(sc$arrows$v1, sc$arrows$v0)
  expect_gt(sc$texts$u, sc$arrows$u0)
  expect_gte(diff(sc$bbox$v), 2 * diff(one$bbox$v) + 2 - 0.5)
  expect_error(iso_compose(x, x, direction = "vertical", align = "top"))
  expect_error(iso_compose(x, x, align = "left"))
})

test_that("multi-line labels widen or lengthen the step", {
  x <- isotib_dim(2, 2)
  label <- "summarize(\n  n = n()\n)"
  one <- scene(iso_compose(x, x, labels = "n", direction = "vertical"))
  three <- scene(iso_compose(x, x, labels = label, direction = "vertical"))
  height <- text_height(three$texts)
  expect_gte(three$arrows$v0 - three$arrows$v1, height)
  expect_gt(diff(three$bbox$v), diff(one$bbox$v))

  # Above a horizontal arrow, the last line sits where a single line does
  flat <- scene(iso_compose(x, x, labels = "n"))
  tall <- scene(iso_compose(x, x, labels = label))
  bottom <- function(sc) sc$texts$v - text_height(sc$texts) / 2
  expect_equal(bottom(tall) - tall$arrows$v0, bottom(flat) - flat$arrows$v0)
  expect_gte(tall$arrows$u1 - tall$arrows$u0 + 1e-9, tall$texts$width)
})

test_that("multi-line labels are drawn from their left edge", {
  x <- isotib_dim(2, 2)
  g <- isotib_grob(iso_compose(x, x, labels = "summarize(\n  n = n()\n)"))
  with_null_device({
    built <- grid::makeContent(g)
    text <- built$children[[2]]
  })
  step <- text$label == "summarize(\n  n = n()\n)"
  expect_equal(text$hjust[step], 0)
})

test_that("label_wrap wraps long labels at spaces", {
  expect_equal(
    wrap_labels("group_by(x) then summarize(n)", 12),
    "group_by(x)\n  then\n  summarize(n)"
  )
  expect_equal(wrap_labels("short", 12), "short")
  expect_equal(
    wrap_labels("keep\nmy lines as they are", 5),
    "keep\nmy lines as they are"
  )
  expect_equal(
    wrap_labels("averyveryverylongword x", 5),
    "averyveryverylongword\n  x"
  )
  expect_null(wrap_labels(NULL, 5))
  expect_equal(wrap_labels("a b c", NULL), "a b c")
  expect_error(wrap_labels("a", 0), "positive whole number")
  expect_error(
    iso_compose(
      isotib_dim(1, 1),
      isotib_dim(1, 1),
      labels = "a",
      label_wrap = "x"
    ),
    "label_wrap"
  )

  x <- isotib_dim(2, 2)
  composed <- iso_compose(x, x, labels = "one two three", label_wrap = 4)
  expect_equal(composed$labels, "one\n  two\n  three")
  expect_equal(
    iso_branch(x, x, labels = "one two", label_wrap = 4)$labels,
    "one\n  two"
  )
  expect_equal(
    iso_merge(x, into = x, label = "one two", label_wrap = 4)$labels,
    "one\n  two"
  )
})

test_that("compositions nest and keep their arrows and labels", {
  x <- isotib_dim(2, 2)
  row <- iso_compose(x, x, labels = "step")
  sc <- scene(iso_compose(row, row, direction = "vertical", arrows = FALSE))
  expect_equal(nrow(sc$arrows), 2)
  expect_equal(sc$texts$label, c("step", "step"))
  expect_length(sc$polys$fill, 4 * length(scene(x)$polys$fill))
  # Left alignment lines up the rows even when their widths differ
  wide <- iso_compose(isotib_dim(2, 6), x)
  placed <- place_panels(list(scene(row), scene(wide)), 2, "left", FALSE)
  expect_equal(placed[[1]]$bbox$u[1], placed[[2]]$bbox$u[1])
  expect_equal(placed[[1]]$bbox$v[1] - placed[[2]]$bbox$v[2], 2)
  with_null_device(expect_invisible(print(iso_compose(
    row,
    wide,
    direction = "vertical"
  ))))
})
