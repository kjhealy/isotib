test_that("iso_branch() validates its input", {
  x <- isotib_dim(2, 2)
  expect_s3_class(iso_branch(x, x, x), c("isotib_branch", "isotib_compose"))
  expect_error(iso_branch(x), "at least one isotib")
  expect_error(iso_branch(mtcars, x), "must be an")
  expect_error(iso_branch(x, x, mtcars), "must be an")
  expect_error(iso_branch(x, x, x, labels = "one"), "length 2")
  expect_error(iso_branch(x, x, spacing = -1), "non-negative")
})

test_that("results are stacked to the right of the input, centred on it", {
  x <- isotib_dim(2, 2)
  one <- scene(x)
  n_poly <- length(one$polys$fill)
  sc <- scene(iso_branch(x, x, x, x))
  expect_length(sc$polys$fill, 4 * n_poly)

  # Input polygons come first; every result lies to its right
  from_u <- sc$polys$u[seq_len(n_poly * 4)]
  rest_u <- sc$polys$u[-seq_len(n_poly * 4)]
  expect_gt(min(rest_u), max(from_u))
  from_v <- sc$polys$v[seq_len(n_poly * 4)]
  expect_equal(mean(range(from_v)), mean(range(sc$polys$v)))
  expect_gte(diff(sc$bbox$v), 3 * diff(one$bbox$v) + 2 * 1.5 - 0.5)
})

test_that("an elbowed arrow leads to each result", {
  x <- isotib_dim(2, 2)
  sc <- scene(iso_branch(x, x, x, labels = c("first", "second")))
  arrows <- sc$arrows
  expect_equal(arrows$head, c(FALSE, FALSE, TRUE, TRUE))
  # Stem, trunk, and arms meet at the trunk
  trunk <- arrows$u1[1]
  expect_equal(arrows$u0[2:4], rep(trunk, 3))
  expect_equal(arrows$u1[2], trunk)
  expect_equal(range(arrows$v0[2], arrows$v1[2]), range(arrows$v0[3:4]))
  expect_true(all(arrows$u1[3:4] > trunk))
  # Labels sit above their own arm
  expect_equal(sc$texts$label, c("first", "second"))
  expect_true(all(sc$texts$v > arrows$v0[3:4]))
  expect_true(all(sc$texts$u > trunk & sc$texts$u < arrows$u1[3:4]))
})

test_that("arms grow for long labels and a single result gives a straight arrow", {
  x <- isotib_dim(2, 2)
  short <- scene(iso_branch(x, x, labels = "a"))
  long <- scene(iso_branch(x, x, labels = "a much longer label for the step"))
  expect_gt(diff(long$bbox$u), diff(short$bbox$u))
  expect_length(unique(c(short$arrows$v0, short$arrows$v1)), 1)
})

test_that("multi-line labels end just above their arrows", {
  x <- isotib_dim(2, 2)
  flat <- scene(iso_branch(x, x, x, labels = c("a", "b")))
  tall <- scene(iso_branch(x, x, x, labels = c("a\n  b\nc", "b")))
  bottom <- function(sc) sc$texts$v - text_height(sc$texts) / 2
  ends <- function(sc) sc$arrows$v0[sc$arrows$head]
  expect_equal(bottom(tall) - ends(tall), bottom(flat) - ends(flat))
})

test_that("branches nest in compositions and draw", {
  x <- isotib_dim(2, 2)
  branch <- iso_branch(x, x, iso_compose(x, x))
  sc <- scene(iso_compose(x, branch))
  expect_length(sc$polys$fill, 5 * length(scene(x)$polys$fill))
  expect_equal(sum(sc$arrows$head), 4)
  expect_gt(iso_asp(branch), 0)
  with_null_device(expect_invisible(print(branch)))
})
