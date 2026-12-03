# Extracted from test-steps.R:10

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
out <- iso_summarize(x, mpg = mean(mpg), n = dplyr::n())
expect_equal(out$cols$name, c("cyl", "mpg", "n"))
expect_equal(out$data$n, c(2L, 4L, 2L))
