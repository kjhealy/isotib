test_that("isotib_grob() returns a grob that builds its content when drawn", {
  g <- isotib_grob(iso_labels(cars_tib()))
  expect_s3_class(g, "isotib_grob")
  with_null_device({
    built <- grid::makeContent(g)
    expect_length(built$children, 3)
    expect_s3_class(built$children[[1]], "polygon")
    expect_s3_class(built$children[[2]], "text")
  })
  expect_error(isotib_grob(mtcars), "must be an")
})

test_that("printing draws and returns the object invisibly", {
  x <- cars_tib()
  with_null_device({
    expect_invisible(print(x))
    expect_invisible(plot(x))
    expect_invisible(print(iso_compose(x, x)))
  })
})

test_that("the figure is scaled to fit and centred", {
  with_null_device({
    grid::pushViewport(grid::viewport(
      width = grid::unit(4, "inches"),
      height = grid::unit(2, "inches")
    ))
    built <- grid::makeContent(isotib_grob(isotib_dim(2, 2)))
    x <- grid::convertX(built$children[[1]]$x, "inches", valueOnly = TRUE)
    y <- grid::convertY(built$children[[1]]$y, "inches", valueOnly = TRUE)
  })
  expect_true(all(x >= 0 & x <= 4))
  expect_true(all(y >= 0 & y <= 2))
  expect_equal(mean(range(x)), 2)
  expect_equal(mean(range(y)), 1)
})
