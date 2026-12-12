test_that("iso_merge() validates its input", {
  x <- isotib_dim(2, 2)
  expect_s3_class(
    iso_merge(x, x, into = x),
    c("isotib_merge", "isotib_compose")
  )
  expect_error(iso_merge(into = x), "at least one isotib")
  expect_error(iso_merge(mtcars, into = x), "must be an")
  expect_error(iso_merge(x, into = mtcars), "must be an")
  expect_error(iso_merge(x, into = x, label = c("a", "b")), "single string")
})

test_that("inputs are stacked on the left and arrows converge on the result", {
  x <- isotib_dim(2, 2)
  n_poly <- length(scene(x)$polys$fill)
  sc <- scene(iso_merge(x, x, x, into = x, label = "combine"))
  expect_length(sc$polys$fill, 4 * n_poly)

  # The result comes last and lies to the right of every input
  input_u <- sc$polys$u[seq_len(3 * n_poly * 4)]
  into_u <- sc$polys$u[-seq_len(3 * n_poly * 4)]
  expect_gt(min(into_u), max(input_u))
  into_v <- sc$polys$v[-seq_len(3 * n_poly * 4)]
  expect_equal(mean(range(into_v)), mean(range(sc$polys$v)))

  arrows <- sc$arrows
  expect_equal(arrows$head, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  trunk <- arrows$u1[1]
  expect_equal(arrows$u1[1:3], rep(trunk, 3))
  expect_equal(arrows$u0[4:5], rep(trunk, 2))
  expect_equal(sc$texts$label, "combine")
  expect_true(sc$texts$u > trunk && sc$texts$u < arrows$u1[5])
})

test_that("a multi-line label ends just above the arrow into the result", {
  x <- isotib_dim(2, 2)
  flat <- scene(iso_merge(x, x, into = x, label = "a"))
  tall <- scene(iso_merge(x, x, into = x, label = "full_join(\n  by = id\n)"))
  bottom <- function(sc) sc$texts$v - text_height(sc$texts) / 2
  root <- function(sc) sc$arrows$v0[sc$arrows$head]
  expect_equal(bottom(tall) - root(tall), bottom(flat) - root(flat))
})

test_that("merges nest in compositions and draw", {
  x <- isotib_dim(2, 2)
  m <- iso_merge(x, x, into = x)
  sc <- scene(iso_compose(m, x))
  expect_equal(sum(sc$arrows$head), 2)
  expect_gt(iso_asp(m), 0)
  with_null_device(expect_invisible(print(m)))
})
