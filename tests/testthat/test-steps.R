test_that("iso_summarize() gives one row per group and carries colours", {
  x <- iso_rows(
    cars_tib(),
    by = cyl,
    fill = c("red", "green", "blue"),
    cols = cyl
  )
  out <- iso_summarize(x, mpg = mean(mpg), n = dplyr::n())
  expect_equal(out$cols$name, c("cyl", "mpg", "n"))
  expect_equal(out$data$n, c(3L, 3L, 2L))
  expect_equal(out$fill[, 1], c("red", "green", "blue"))
  expect_true(all(out$fill[, 2:3] == x$theme$highlight))
  expect_equal(out$rows$group, rep(0L, 3))
  expect_equal(out$by, character())
})

test_that("iso_summarize() peels off the last grouping variable", {
  x <- cars_tib() |>
    iso_rows(by = c(cyl, wt), gap = 0.5) |>
    iso_colour(by = cyl, fill = c("red", "green", "blue"))
  out <- iso_summarize(x, n = dplyr::n())
  expect_equal(out$by, "cyl")
  expect_equal(out$opts$row_gap, 0.5)
  expect_equal(out$rows$group, match(out$data$cyl, c(4, 6, 8)))
  expect_equal(
    out$fill[, 1:2],
    cbind(out$fill[, 1], out$fill[, 1])
  )
  expect_equal(out$fill[, 1], c("red", "green", "blue")[out$rows$group])
  expect_true(all(out$fill[, 3] == x$theme$highlight))

  again <- iso_summarize(out, n = sum(n))
  expect_equal(again$by, character())
  expect_equal(again$data$n, c(3L, 3L, 2L))
  expect_equal(again$fill[, 1], c("red", "green", "blue"))
})

test_that("iso_summarize() takes .groups and .gap", {
  x <- iso_rows(cars_tib(), by = c(cyl, wt))
  expect_equal(
    iso_summarize(x, n = dplyr::n(), .groups = "drop")$by,
    character()
  )
  kept <- iso_summarize(x, n = dplyr::n(), .groups = "keep", .gap = 0.2)
  expect_equal(kept$by, c("cyl", "wt"))
  expect_equal(kept$rows$group, seq_len(nrow(kept$data)))
  expect_equal(kept$opts$row_gap, 0.2)
  expect_error(iso_summarize(x, n = dplyr::n(), .groups = "nope"), ".groups")
})

test_that("iso_summarize() works without groups and inherits style", {
  x <- iso_labels(iso_theme(cars_tib(), depth = 0.5))
  out <- iso_summarise(x, mpg = mean(mpg), .fill = "red")
  expect_equal(nrow(out$data), 1)
  expect_equal(unname(out$fill[1, 1]), "red")
  expect_equal(out$theme$depth, 0.5)
  expect_true(out$opts$col_labels)
})

test_that("iso_mutate() highlights new and changed columns only", {
  x <- iso_rows(cars_tib(), by = cyl, fill = TRUE, cols = cyl)
  out <- iso_mutate(x, ratio = hp / mpg, wt = wt * 2)
  expect_equal(out$cols$name, c("cyl", "mpg", "hp", "wt", "ratio"))
  expect_true(all(out$fill[, 4:5] == x$theme$highlight))
  expect_equal(out$fill[, 1:3], x$fill[, 1:3])
  expect_equal(out$rows, x$rows)
  expect_equal(out$by, "cyl")
})

test_that("iso_mutate() computes by group and handles removed columns", {
  x <- iso_rows(cars_tib(), by = cyl)
  out <- iso_mutate(x, n = dplyr::n(), hp = NULL)
  expect_equal(out$data$n, rep(c(3L, 3L, 2L), c(3, 3, 2)))
  expect_equal(out$cols$name, c("cyl", "mpg", "wt", "n"))
  expect_true(all(out$fill[, 1:3] == x$theme$fill))
})

test_that("iso_mutate() keeps column groups and puts new columns in their own", {
  x <- iso_cols(cars_tib(), mpg, hp)
  out <- iso_mutate(x, z = 1)
  expect_equal(out$cols$group, c(0L, 1L, 2L, 0L, 3L))
})

test_that("iso_across() highlights whole columns", {
  out <- iso_across(isotib(head(iris)), where(is.numeric), fill = "red")
  expect_true(all(out$fill[, 1:4] == "red"))
  expect_true(all(out$fill[, 5] != "red"))
})
