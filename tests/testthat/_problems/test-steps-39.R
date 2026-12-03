# Extracted from test-steps.R:39

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "isotib", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
x <- iso_rows(cars_tib(), by = cyl)
out <- iso_mutate(x, n = dplyr::n(), hp = NULL)
expect_equal(out$data$n, rep(c(2L, 4L, 2L), c(2, 4, 2)))
