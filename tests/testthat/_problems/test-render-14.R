# Extracted from test-render.R:14

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "isotib", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
polys <- cube_polygons(c(0, 1), c(0, 0), c("#FF0000", "#00FF00"))
expect_length(polys$u, 24)
expect_length(polys$v, 24)
expect_length(polys$fill, 6)
expect_equal(polys$fill[c(3, 6)], c("#00FF00FF", "#FF0000FF"))
