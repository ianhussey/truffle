#' Split Data into Two Files with Mismatched IDs
#'
#' Splits a dataset into two tables that must be joined, as when
#' demographics and responses are collected or stored separately. The ids in
#' the second table are written differently (e.g., `"P007"` for 7, sometimes
#' with stray spaces or lower case), and a few participants appear in only
#' one table. Students must clean the keys, join the tables, and check what
#' was lost.
#'
#' @param .data A data frame with an id column.
#' @param cols Columns that go into the second table. Default `c("age",
#'   "gender")` where present.
#' @param id_col Name of the id column. Default `"id"`.
#' @param id_prefix Prefix for ids in the second table. Default `"P"`.
#' @param id_width Zero-padded width of the number after the prefix. Default 3.
#' @param p_messy_id Proportion of second-table ids with stray spaces or a
#'   lower-case prefix. Default 0.05.
#' @param p_only_first,p_only_second Proportion of participants who appear
#'   only in the first or only in the second table. Defaults 0.03.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A list of two data frames, `first` (the id and all other columns)
#'   and `second` (the reformatted id and `cols`), in random row order for
#'   `second`. The attribute `"unmatched"` lists the ids found in only one
#'   table.
#' @examples
#' dat <- truffle_likert(n_per_condition = 10, n_items = 3, seed = 1) |>
#'   truffle_demographics()
#' parts <- dirt_split(dat, seed = 1)
#' head(parts$first)
#' head(parts$second)
#' attr(parts, "unmatched")
#' @export
dirt_split <- function(
  .data,
  cols = intersect(c("age", "gender"), names(.data)),
  id_col = "id",
  id_prefix = "P",
  id_width = 3,
  p_messy_id = 0.05,
  p_only_first = 0.03,
  p_only_second = 0.03,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  if (!id_col %in% names(.data)) {
    stop("`id_col` '", id_col, "' not found in `.data`.")
  }
  if (length(cols) == 0 || length(setdiff(cols, names(.data))) > 0) {
    stop("`cols` must name existing columns for the second table.")
  }
  if (!is.null(seed)) {
    set.seed(seed)
  }
  n <- nrow(.data)
  ids <- .data[[id_col]]
  first <- .data[setdiff(names(.data), cols)]
  second <- .data[c(id_col, cols)]

  num <- suppressWarnings(as.numeric(as.character(ids)))
  new_id <- ifelse(
    is.na(num),
    paste0(id_prefix, ids),
    paste0(id_prefix, formatC(num, width = id_width, flag = "0", format = "d"))
  )
  k <- round(p_messy_id * n)
  if (k > 0) {
    idx <- sample.int(n, k)
    new_id[idx] <- vapply(new_id[idx], function(v) {
      switch(sample(c("space", "lower", "both"), 1),
             space = paste0(v, " "),
             lower = tolower(v),
             both = paste0(" ", tolower(v)))
    }, character(1))
  }
  second[[id_col]] <- new_id

  k1 <- round(p_only_first * n)
  k2 <- round(p_only_second * n)
  drop <- sample.int(n, k1 + k2)
  only_first <- drop[seq_len(k1)]
  only_second <- drop[k1 + seq_len(k2)]
  keep2 <- setdiff(seq_len(n), only_first)
  keep1 <- setdiff(seq_len(n), only_second)

  first <- first[keep1, , drop = FALSE]
  second <- second[keep2, , drop = FALSE]
  second <- second[sample.int(nrow(second)), , drop = FALSE]
  rownames(first) <- rownames(second) <- NULL
  for (nm in setdiff(names(attributes(.data)), c("names", "row.names", "class"))) {
    attr(first, nm) <- attr(.data, nm)
  }

  out <- list(first = first, second = second)
  attr(out, "unmatched") <- list(only_first = ids[only_first],
                                 only_second = ids[only_second])
  out
}
