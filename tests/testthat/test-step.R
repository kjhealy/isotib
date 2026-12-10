step_tib <- function() {
  df <- tibble::tibble(
    id = 1:6,
    country = c("FR", "US", "BR", "FR", "US", "FR"),
    spend = c(1100, NA, 500, 1200, 1800, 600)
  )
  isotib(df) |>
    iso_colour(by = country, fill = c(BR = "green", FR = "gold", US = "pink"))
}

test_that("iso_step() keeps the appearance of surviving rows", {
  x <- iso_highlight(step_tib(), rows = 4, cols = spend, fill = "red")
  out <- iso_step(x, dplyr::filter, country != "BR")
  expect_equal(out$data$id, c(1L, 2L, 4L, 5L, 6L))
  expect_equal(out$rows$label, c("1", "2", "4", "5", "6"))
  expect_equal(out$fill, x$fill[c(1, 2, 4, 5, 6), ])
  expect_false(any(out$rows$ghost))
})

test_that("iso_step() follows rows when they are reordered", {
  x <- step_tib()
  out <- iso_step(x, \(d) dplyr::arrange(d, dplyr::desc(id)))
  expect_equal(out$data$id, 6:1)
  expect_equal(out$fill, x$fill[6:1, ])
  expect_equal(out$rows$label, as.character(6:1))
})

test_that("iso_step() highlights new and changed columns", {
  x <- iso_cols(step_tib(), spend)
  out <- iso_step(x, dplyr::mutate, spend = spend * 2, z = 1, .fill = "blue")
  expect_true(all(out$fill[, 3] == "blue"))
  expect_true(all(out$fill[, 4] == "blue"))
  expect_equal(out$fill[, 2], x$fill[, 2])
  expect_equal(out$cols$group, c(0L, 0L, 1L, 2L))
})

test_that("iso_step() keeps column labels and drops the tracking column", {
  x <- iso_labels(step_tib(), cols = c("ID", "Country", "Spend"))
  out <- iso_step(x, dplyr::slice, 2:3)
  expect_equal(names(out$data), c("id", "country", "spend"))
  expect_equal(out$cols$label, c("ID", "Country", "Spend"))
})

test_that("iso_step() can leave dropped rows as ghosts", {
  x <- step_tib()
  out <- iso_step(x, dplyr::filter, country != "BR", .dropped = "ghost")
  expect_equal(out$data$id, 1:6)
  expect_equal(out$rows$ghost, c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(out$fill, x$fill)

  # Ghosts go at the end if the step reordered rows
  sorted <- iso_step(
    x,
    \(d) dplyr::filter(dplyr::arrange(d, dplyr::desc(id)), id != 3),
    .dropped = "ghost"
  )
  expect_equal(sorted$data$id, c(6, 5, 4, 2, 1, 3))
  expect_equal(sorted$rows$ghost, c(rep(FALSE, 5), TRUE))
})

test_that("ghost rows are drawn faded and left out of later steps", {
  x <- iso_step(step_tib(), dplyr::filter, id > 4, .dropped = "ghost")
  polys <- scene(x)$polys
  expect_true(any(polys$col != x$theme$outline))

  next_step <- iso_mutate(x, n = dplyr::n())
  expect_equal(next_step$data$id, 5:6)
  expect_false(any(next_step$rows$ghost))
  expect_equal(nrow(iso_filter(x, id > 0)$data), 2)
  expect_equal(nrow(iso_summarize(x, n = dplyr::n())$data), 1)
  expect_equal(iso_summarize(x, n = dplyr::n())$data$n, 2L)
})

test_that("iso_step() works by group and takes grouping from the result", {
  x <- iso_rows(step_tib(), by = country, gap = 1)
  out <- iso_step(x, dplyr::slice, 1)
  expect_equal(out$data$country, c("BR", "FR", "US"))
  expect_equal(out$by, "country")
  expect_equal(out$rows$group, 1:3)

  ungrouped <- iso_step(x, dplyr::ungroup)
  expect_equal(ungrouped$by, character())
  expect_true(all(ungrouped$rows$group == 0))

  grouped <- iso_step(step_tib(), dplyr::group_by, country)
  expect_equal(grouped$by, "country")
  expect_equal(grouped$data$country, sort(step_tib()$data$country))
})

test_that("iso_step() keeps groups given by size", {
  x <- iso_rows(step_tib(), groups = c(2, 4))
  out <- iso_step(x, dplyr::filter, id != 1)
  expect_equal(out$rows$group, c(1L, 2L, 2L, 2L, 2L))
})

test_that("iso_step() warns and starts afresh when rows can't be followed", {
  x <- iso_theme(step_tib(), depth = 0.3)
  expect_warning(
    out <- iso_step(x, \(d) dplyr::summarise(d, n = dplyr::n())),
    "Can't follow rows"
  )
  expect_equal(out$data$n, 6L)
  expect_equal(out$theme$depth, 0.3)
})

test_that("iso_step() checks its input and output", {
  x <- step_tib()
  expect_error(iso_step(x, \(d) 1), "must return a data frame")
  expect_error(iso_step(x, dplyr::filter, id > 10), "no rows to draw")
  expect_error(iso_step(x, dplyr::filter, id > 0, .dropped = "x"), ".dropped")
  bad <- isotib(tibble::tibble(.isotib_row = 1))
  expect_error(iso_step(bad, identity), ".isotib_row")
  all_ghost <- iso_filter(x, id > 10, .dropped = "ghost")
  expect_true(all(all_ghost$rows$ghost))
})

test_that("wrappers apply the dplyr verbs", {
  x <- step_tib()
  expect_equal(iso_filter(x, spend > 1000)$data$id, c(1L, 4L, 5L))
  expect_equal(iso_arrange(x, country, id)$data$id, c(3L, 1L, 4L, 6L, 2L, 5L))
  expect_equal(names(iso_select(x, country, spend)$data), c("country", "spend"))
  expect_equal(iso_select(x, spend)$fill[, 1], x$fill[, 3])
  expect_equal(iso_slice(x, c(5, 1))$data$id, c(5L, 1L))
  expect_equal(iso_drop_na(x)$data$id, c(1L, 3L, 4L, 5L, 6L))
  expect_equal(iso_drop_na(x, country)$data$id, 1:6)
  expect_equal(
    iso_drop_na(x, .dropped = "ghost")$rows$ghost,
    c(FALSE, TRUE, rep(FALSE, 4))
  )
})

test_that("iso_arrange() sorts within row groups", {
  x <- iso_rows(step_tib(), by = country)
  out <- iso_arrange(x, dplyr::desc(id))
  expect_equal(out$data$id, c(3L, 6L, 4L, 1L, 5L, 2L))
})

test_that("labels from a column follow rows through steps", {
  x <- iso_labels(step_tib(), rows = id)
  out <- iso_arrange(iso_filter(x, country != "BR"), country)
  expect_equal(out$rows$label, c("1", "4", "6", "2", "5"))
})
