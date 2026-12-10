join_pieces <- function() {
  list(
    x = isotib(tibble::tibble(
      name = c("Ana", "Ben", "Cai"),
      dept = c("A", "B", "C")
    )) |>
      iso_highlight(fill = "gold"),
    y = isotib(tibble::tibble(dept = c("A", "B", "D"), floor = c(1, 2, 4))) |>
      iso_highlight(fill = "pink")
  )
}

test_that("a left join keeps colours from x and from matched rows of y", {
  p <- join_pieces()
  out <- iso_join(p$x, p$y, by = "dept")
  expect_equal(out$data$floor, c(1, 2, NA))
  expect_true(all(out$fill[, 1:2] == "gold"))
  expect_equal(out$fill[, 3], c("pink", "pink", out$theme$missing))
})

test_that("a full join takes keys from y for rows only y has", {
  p <- join_pieces()
  out <- iso_join(p$x, p$y, type = "full")
  expect_equal(out$data$dept, c("A", "B", "C", "D"))
  expect_equal(out$fill[4, ], c(out$theme$missing, "pink", "pink"))
  expect_equal(out$fill[3, 3], out$theme$missing)
})

test_that("inner and right joins follow the matched rows", {
  p <- join_pieces()
  inner <- iso_join(p$x, p$y, by = "dept", type = "inner")
  expect_equal(inner$data$name, c("Ana", "Ben"))
  expect_false(any(inner$fill == inner$theme$missing))
  right <- iso_join(p$x, p$y, by = "dept", type = "right")
  expect_equal(right$data$dept, c("A", "B", "D"))
  expect_equal(right$fill[3, 1], right$theme$missing)
})

test_that("keys with different names and join_by() are supported", {
  p <- join_pieces()
  y <- isotib(tibble::tibble(code = c("A", "C"), floor = c(1, 3))) |>
    iso_highlight(fill = "pink")
  out <- iso_join(p$x, y, by = c(dept = "code"), type = "full")
  expect_equal(out$data$dept, c("A", "B", "C"))
  expect_equal(out$fill[, 3], c("pink", out$theme$missing, "pink"))

  jb <- iso_join(p$x, y, by = dplyr::join_by(dept == code), type = "full")
  expect_equal(jb$fill, out$fill)
  expect_error(iso_join(p$x, y, by = 1), "must be a character")
  expect_error(iso_join(p$x, iso_select(y, floor)), "no columns in common")
})

test_that("shared columns are told apart by their suffixes", {
  x <- isotib(tibble::tibble(k = 1:2, v = 3:4)) |> iso_highlight(fill = "gold")
  y <- isotib(tibble::tibble(k = 1:2, v = 5:6)) |> iso_highlight(fill = "pink")
  out <- iso_join(x, y, by = "k", suffix = c("_x", "_y"))
  expect_equal(names(out$data), c("k", "v_x", "v_y"))
  expect_equal(unname(out$fill[1, ]), c("gold", "gold", "pink"))
})

test_that("key columns can be painted and x's row groups are kept", {
  p <- join_pieces()
  x <- iso_rows(p$x, by = name)
  out <- iso_join(x, p$y, by = "dept", .key_fill = "blue")
  expect_true(all(out$fill[, 2] == "blue"))
  expect_equal(out$by, "name")
})

test_that("filtering joins work like a filter and can leave ghosts", {
  p <- join_pieces()
  semi <- iso_join(p$x, p$y, type = "semi")
  expect_equal(semi$data$name, c("Ana", "Ben"))
  anti <- iso_join(p$x, p$y, type = "anti", .dropped = "ghost")
  expect_equal(anti$rows$ghost, c(TRUE, TRUE, FALSE))
  expect_error(iso_join(p$x, p$y, .dropped = "ghost"), "only applies")
})
