# Extracted from test-rows.R:5

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "isotib", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
x <- iso_rows(cars_tib(), by = cyl)
expect_equal(x$by, "cyl")
expect_equal(x$rows$group, c(1L, 1L, 2L, 2L, 2L, 2L, 3L, 3L))
expect_equal(x$data$cyl, c(4, 4, 6, 6, 6, 6, 8, 8))
