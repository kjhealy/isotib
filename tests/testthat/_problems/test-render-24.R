# Extracted from test-render.R:24

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "isotib", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
expect_equal(shade_colour("#808080", 0), "#808080")
expect_equal(shade_colour("#808080", 1), "#000000")
expect_equal(shade_colour("#808080", -1), "#FFFFFF")
