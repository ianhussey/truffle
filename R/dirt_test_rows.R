#' Add Researcher Test Rows
#'
#' Adds rows like those left behind when researchers test their survey
#' before data collection: an id such as 0 or 999, every item answered with
#' the same extreme value, an implausibly short completion time, and a date
#' before data collection started. Students should spot and remove them.
#'
#' @param .data A data frame.
#' @param n Number of test rows. Default 3.
#' @param cols Optional item columns; defaults as in [dirt_careless()].
#' @param col_pattern Regular expression for item columns when `cols` is
#'   `NULL` and there is no answer key. Default `"^X"`.
#' @param time_col Optional numeric column of completion times, set to 5
#'   to 30 for test rows. Default `"completion_time"` if present.
#' @param date_col Optional character or Date column of dates, set to a few
#'   days before the earliest date. Default `"date"` if present.
#' @param position Where the test rows go: `"top"` (default, as they are
#'   usually recorded first) or `"random"`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the test rows added. The attribute `"test_rows"`
#'   gives their row numbers.
#' @examples
#' dat <- truffle_likert(n_per_condition = 10, n_items = 4, seed = 1)
#' out <- dirt_test_rows(dat, seed = 1)
#' head(out, 4)
#' attr(out, "test_rows")
#' @export
dirt_test_rows <- function(
  .data,
  n = 3,
  cols = NULL,
  col_pattern = "^X",
  time_col = if ("completion_time" %in% names(.data)) "completion_time" else NULL,
  date_col = if ("date" %in% names(.data)) "date" else NULL,
  position = c("top", "random"),
  seed = NULL
) {
  stopifnot(is.data.frame(.data), n >= 0)
  position <- match.arg(position)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  if (n == 0 || nrow(.data) == 0) {
    attr(.data, "test_rows") <- integer(0)
    return(.data)
  }
  info <- .item_info(.data, cols, col_pattern)
  tst <- .data[sample.int(nrow(.data), n, replace = TRUE), , drop = FALSE]

  if ("id" %in% names(tst)) {
    ids <- if (is.numeric(.data$id)) {
      c(0, 999, 9999, -1, 99999)
    } else {
      c("test", "TEST", "test2", "pilot", "admin")
    }
    tst$id <- rep_len(ids, n)
  }
  for (i in seq_len(n)) {
    v <- sample(c("min", "max", "same"), 1)
    for (c_i in seq_len(nrow(info))) {
      cc <- info$item[c_i]
      val <- switch(v, min = 1, max = info$n_levels[c_i],
                    same = min(3, info$n_levels[c_i]))
      tst[[cc]][i] <- if (is.character(tst[[cc]])) as.character(val) else val
    }
  }
  if (!is.null(time_col)) {
    t <- round(stats::runif(n, 5, 30))
    tst[[time_col]] <- if (is.character(tst[[time_col]])) as.character(t) else t
  }
  if (!is.null(date_col)) {
    d <- .data[[date_col]]
    first <- if (inherits(d, "Date")) {
      min(d, na.rm = TRUE)
    } else {
      dd <- suppressWarnings(as.Date(d, optional = TRUE))
      if (all(is.na(dd))) as.Date(NA) else min(dd, na.rm = TRUE)
    }
    if (!is.na(first)) {
      td <- first - sample(1:14, n, replace = TRUE)
      tst[[date_col]] <- if (inherits(d, "Date")) td else format(td, "%Y-%m-%d")
    }
  }

  out <- if (position == "top") {
    rbind(tst, .data)
  } else {
    pos <- sort(sample.int(nrow(.data) + n, n))
    res <- .data[rep(NA_integer_, nrow(.data) + n), , drop = FALSE]
    res[pos, ] <- tst
    res[-pos, ] <- .data
    res
  }
  rownames(out) <- NULL
  for (nm in setdiff(names(attributes(.data)), c("names", "row.names", "class"))) {
    attr(out, nm) <- attr(.data, nm)
  }
  attr(out, "test_rows") <- if (position == "top") seq_len(n) else pos
  out
}
