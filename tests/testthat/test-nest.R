skip_if_not_installed("tidyr")

nest_df <- function() {
  tibble::tibble(
    country = rep(c("AU", "JP", "NZ"), each = 3),
    year = rep(2015:2017, 3),
    life_exp = c(82.4, 82.5, 82.6, 83.8, 84.0, 84.2, 81.4, 81.6, 81.8)
  )
}

coloured <- function() {
  isotib(nest_df()) |>
    iso_colour(by = country, fill = c(AU = "gold", JP = "pink", NZ = "skyblue"))
}

test_that("iso_nest() packs rows into tables that keep their colours", {
  x <- coloured()
  x$fill[2, 3] <- "red"
  out <- iso_nest(x, .by = country)
  expect_equal(out$data$country, c("AU", "JP", "NZ"))
  expect_equal(out$fill[, 1], c("gold", "pink", "skyblue"))
  expect_equal(out$fill[, 2], rep(x$theme$fill, 3))
  au <- out$data$data[[1]]
  expect_equal(inner_fill(au, "grey"), x$fill[1:3, 2:3])
  expect_equal(inner_fill(au, "grey")[2, 2], "red")
})

test_that("iso_nest() takes column specs, row groups, or nothing", {
  x <- coloured()
  spec <- iso_nest(x, values = c(year, life_exp))
  expect_equal(names(spec$data), c("country", "values"))

  grouped <- isotib(nest_df()) |> iso_rows(by = country, fill = TRUE)
  by_groups <- iso_nest(grouped)
  expect_equal(by_groups$data$country, c("AU", "JP", "NZ"))
  expect_equal(by_groups$rows$group, rep(0L, 3))

  all <- iso_nest(x)
  expect_equal(nrow(all$data), 1)
  expect_equal(dim(inner_fill(all$data$data[[1]], "grey")), c(9L, 3L))
})

test_that("iso_unnest() gives values their colours back", {
  x <- coloured()
  x$fill[5, 3] <- "red"
  back <- iso_unnest(iso_nest(x, .by = country), data)
  expect_equal(back$data, x$data)
  expect_equal(back$fill, x$fill)

  sep <- iso_nest(x, .by = country, .names_sep = "_")
  expect_equal(names(sep$data$data[[1]]), c("year", "life_exp"))
  expect_equal(iso_unnest(sep, data, names_sep = "_")$fill, x$fill)
})

test_that("iso_unnest() handles vectors, empty cells, and plain tables", {
  x <- isotib(tibble::tibble(
    id = 1:3,
    v = list(1:2, NULL, 3L)
  ))
  x$fill[, 2] <- c("gold", "pink", "skyblue")
  out <- iso_unnest(x, v)
  expect_equal(out$data$v, 1:3)
  expect_equal(out$fill[, 2], c("gold", "gold", "skyblue"))

  kept <- iso_unnest(x, v, keep_empty = TRUE)
  expect_equal(kept$fill[3, 2], x$theme$missing)

  plain <- isotib(tidyr::nest(nest_df(), .by = country))
  plain$fill[, 2] <- c("gold", "pink", "skyblue")
  out <- iso_unnest(plain, data)
  expect_equal(out$fill[, 3], rep(c("gold", "pink", "skyblue"), each = 3))
})

test_that("inner colours travel with rows and are forgotten when changed", {
  nested <- iso_nest(coloured(), .by = country)
  moved <- iso_arrange(nested, dplyr::desc(country))
  expect_equal(
    inner_fill(moved$data$data[[1]], "grey"),
    matrix("skyblue", 3, 2)
  )

  # Sorting inside each table keeps its size but changes its contents
  changed <- iso_mutate(
    nested,
    data = lapply(data, \(d) dplyr::arrange(d, dplyr::desc(year)))
  )
  expect_null(attr(changed$data$data[[1]], inner_fill_attr))
  expect_equal(
    inner_fill(changed$data$data[[1]], changed$fill[1, 2]),
    matrix(changed$theme$highlight, 3, 2)
  )
})

test_that("inner_fill() falls back when the record no longer fits", {
  inner <- set_inner_fill(data.frame(a = 1:2), matrix("red", 2, 1))
  expect_equal(inner_fill(inner, "grey"), matrix("red", 2, 1))
  expect_equal(
    inner_fill(inner[1, , drop = FALSE], "grey"),
    matrix("grey", 1, 1)
  )
})

test_that("list-column cells are drawn as grids, diamonds, or nothing", {
  x <- isotib(tibble::tibble(
    a = 1:4,
    l = list(data.frame(p = 1:3, q = 1:3), 1:5, NULL, data.frame(z = 1:20))
  ))
  sc <- scene(x)
  cubes <- 3 * 4 * 2
  # A 3 by 2 grid, one diamond, nothing, and a grid capped at 6 rows: five
  # rows and three dots to show there are more
  expect_length(sc$polys$fill, cubes + 6 + 1 + 0 + 5 + 3)
  expect_length(sc$polys$col, length(sc$polys$fill))
  expect_length(sc$polys$lwd, length(sc$polys$fill))

  # List cells are pale
  plain <- scene(isotib(tibble::tibble(a = 1:4, l = 1:4)))
  expect_false(identical(sc$polys$fill[1:cubes], plain$polys$fill))

  with_null_device(grid::grid.draw(isotib_grob(x)))
})

test_that("marks on ghost rows fade", {
  x <- isotib(tibble::tibble(id = 1:2, l = list(1, 2)))
  x$fill[, 2] <- "red"
  ghost <- iso_filter(x, id == 1, .dropped = "ghost")
  sc <- scene(ghost)
  marks <- utils::tail(sc$polys$fill, 2)
  expect_equal(marks[1], "red")
  expect_equal(marks[2], shade_colour("red", -x$theme$ghost))
})

test_that("tables too big to draw in full show dots for the rest", {
  mark <- function(value) cell_mark(value, "red", "black", 0, 0)
  fits <- mark(as.data.frame(matrix(1, 6, 4)))
  expect_equal(fits$fill, rep("red", 24))

  wide <- mark(as.data.frame(matrix(1, 2, 9)))
  expect_equal(wide$fill, c(rep("red", 2 * 3), rep("black", 3)))

  both <- mark(as.data.frame(matrix(1, 12, 9)))
  expect_equal(both$fill, c(rep("red", 5 * 3), rep("black", 6)))
  expect_length(both$u, 4 * (15 + 6))
})

test_that("inner colours survive joins, binds, and pivots", {
  nested <- iso_nest(coloured(), .by = country)
  first_fill <- function(out, col = "data") {
    vapply(
      out$data[[col]],
      function(d) {
        if (is.data.frame(d)) inner_fill(d, "none")[1, 1] else NA_character_
      },
      character(1)
    )
  }
  y <- isotib(tibble::tibble(country = c("NZ", "AU", "XX"), pop = 1:3))
  expect_equal(
    first_fill(iso_join(nested, y, by = "country", type = "right")),
    c("gold", "skyblue", NA_character_)
  )
  expect_equal(
    first_fill(iso_bind_rows(nested, nested)),
    rep(c("gold", "pink", "skyblue"), 2)
  )
  long <- iso_pivot_longer(nested, data)
  expect_equal(first_fill(long, "value"), c("gold", "pink", "skyblue"))
  wide <- iso_pivot_wider(long, names_from = name, values_from = value)
  expect_equal(first_fill(wide), c("gold", "pink", "skyblue"))
})
