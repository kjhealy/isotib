cars_tib <- function() {
  isotib(mtcars[c(1:3, 5:7, 19:20), c("cyl", "mpg", "hp", "wt")])
}

with_null_device <- function(code) {
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  force(code)
}
