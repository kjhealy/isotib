# Build an isotib of `result` whose cells look like the cells they came from
# in one or more input isotibs.
#
# `rows` is an integer matrix with one row per row of `result` and one column
# per input: the row of that input each result row came from, or NA.
# `cols` is an integer matrix with one row per input and one column per
# column of `result`: the column of that input each result column came from,
# or NA.
#
# A cell takes its colour from the first input that supplies both its row and
# its column. A cell in a column that some input supplies, but not for that
# row, is a gap the operation filled with NA and gets `missing`. A column no
# input supplies is new and gets `highlight`. Row labels and column labels
# come from the first input that supplies them. Theme and options come from
# the first input.
assemble <- function(result, inputs, rows, cols, highlight, missing) {
  out <- inherit_style(new_isotib(result), inputs[[1]])
  n <- nrow(result)
  for (j in seq_len(ncol(result))) {
    if (all(is.na(cols[, j]))) {
      out$fill[, j] <- highlight
      next
    }
    fill <- rep(NA_character_, n)
    for (k in seq_along(inputs)) {
      if (is.na(cols[k, j])) {
        next
      }
      take <- is.na(fill) & !is.na(rows[, k])
      fill[take] <- inputs[[k]]$fill[cbind(rows[take, k], cols[k, j])]
    }
    fill[is.na(fill)] <- missing
    out$fill[, j] <- fill
    first <- which(!is.na(cols[, j]))[1]
    out$cols$label[j] <- inputs[[first]]$cols$label[cols[first, j]]
  }

  label <- rep(NA_character_, n)
  for (k in seq_along(inputs)) {
    take <- is.na(label) & !is.na(rows[, k])
    label[take] <- inputs[[k]]$rows$label[rows[take, k]]
  }
  out$rows$label <- dplyr::coalesce(label, as.character(seq_len(n)))
  out
}

# Column positions in `x` for each name in `names`, NA where absent
col_positions <- function(x, names) {
  match(names, x$cols$name)
}

check_isotibs <- function(inputs, call = caller_env()) {
  if (length(inputs) == 0) {
    cli::cli_abort("{.arg ...} must contain at least one isotib.", call = call)
  }
  for (i in seq_along(inputs)) {
    check_isotib(inputs[[i]], arg = paste0("..", i), call = call)
  }
  lapply(inputs, drop_ghosts)
}
