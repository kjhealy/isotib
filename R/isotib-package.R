#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom rlang %||% enquo enquos quo_is_null eval_tidy caller_env
## usethis namespace: end
NULL

# Default column names for iso_pivot_wider(), selected with tidyselect
utils::globalVariables(c("name", "value"))
