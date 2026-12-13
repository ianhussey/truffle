#' Deliver Item Responses in Long Format
#'
#' Reshapes item columns to long format, one row per participant and item,
#' as some platforms and lab software export them. Students must reshape the
#' data to wide format (e.g., with `tidyr::pivot_wider()`) before scoring.
#'
#' @param .data A data frame.
#' @param cols Optional item columns; defaults as in [dirt_value_labels()].
#' @param col_pattern Regular expression for item columns when `cols` is
#'   `NULL` and there is no answer key. Default `"^X"`.
#' @param names_to,values_to Names of the new item-name and response
#'   columns. Defaults `"item"` and `"response"`.
#' @param shuffle Logical. Shuffle the row order, as when responses are
#'   logged in the order they were given? Default `FALSE`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A data frame in long format: all non-item columns, then
#'   `names_to` and `values_to`. Attributes of `.data` (such as the answer
#'   key) are kept.
#' @examples
#' dat <- truffle_likert(n_per_condition = 3, n_items = 3, seed = 1)
#' dirt_long(dat)
#' @export
dirt_long <- function(
  .data,
  cols = NULL,
  col_pattern = "^X",
  names_to = "item",
  values_to = "response",
  shuffle = FALSE,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  if (!is.null(seed)) {
    set.seed(seed)
  }
  info <- .item_info(.data, cols, col_pattern)
  # mixed types (e.g., after messy missing codes) become character
  vals <- .data[info$item]
  if (length(unique(vapply(vals, function(v) class(v)[1], character(1)))) > 1) {
    vals[] <- lapply(vals, as.character)
    .data[info$item] <- vals
  }
  out <- tidyr::pivot_longer(
    .data,
    cols = tidyselect::all_of(info$item),
    names_to = names_to,
    values_to = values_to
  )
  if (shuffle) {
    out <- out[sample.int(nrow(out)), , drop = FALSE]
  }
  for (nm in setdiff(names(attributes(.data)), c("names", "row.names", "class"))) {
    attr(out, nm) <- attr(.data, nm)
  }
  out
}
