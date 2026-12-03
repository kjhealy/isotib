# Extracted from test-rows.R:29

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "isotib", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
x <- iso_rows(
  cars_tib(),
  by = cyl,
  fill = c("red", "green", "blue"),
  cols = cyl
)
expect_equal(x$fill[, 1], rep(c("red", "green", "blue"), c(2, 4, 2)))
