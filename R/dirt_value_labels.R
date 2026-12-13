#' Replace Likert Numbers with Text Labels
#'
#' Writes item responses as their response-option labels (e.g.,
#' `"Strongly agree"`), as many survey platforms export them. Students must
#' recode the text to numbers in the right order before scoring. Optionally
#' some labels are written inconsistently (case, spacing).
#'
#' @param .data A data frame.
#' @param cols Optional item columns. If `NULL`, the items in the answer key
#'   from [truffle_likert()] are used, or else columns matching
#'   `col_pattern`.
#' @param col_pattern Regular expression for item columns when `cols` is
#'   `NULL` and there is no answer key. Default `"^X"`.
#' @param labels Optional character vector of labels, from lowest to
#'   highest, used for every column. If `NULL`, agreement labels are chosen
#'   to fit each column's number of response options (4, 5 or 7; other
#'   lengths label only the end points, e.g. `"1 (Strongly disagree)"`).
#' @param p_inconsistent Proportion of labels written inconsistently.
#'   Default 0.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the item columns as character labels. Values outside
#'   the label range (e.g., impossible values) are kept as numbers in text.
#'   The attribute `"value_labels"` lists the labels used per column.
#' @examples
#' dat <- truffle_likert(n_per_condition = 5, n_items = 3, n_levels = 5, seed = 1)
#' dirt_value_labels(dat)
#' @export
dirt_value_labels <- function(
  .data,
  cols = NULL,
  col_pattern = "^X",
  labels = NULL,
  p_inconsistent = 0,
  seed = NULL
) {
  stopifnot(is.data.frame(.data), p_inconsistent >= 0, p_inconsistent <= 1)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  info <- .item_info(.data, cols, col_pattern)
  used <- list()
  for (i in seq_len(nrow(info))) {
    cc <- info$item[i]
    lab <- labels %||% .agreement_labels(info$n_levels[i])
    x <- suppressWarnings(as.numeric(as.character(.data[[cc]])))
    out <- as.character(.data[[cc]])
    ok <- !is.na(x) & x %in% seq_along(lab)
    out[ok] <- lab[x[ok]]
    if (p_inconsistent > 0) {
      w <- which(ok & stats::runif(length(x)) < p_inconsistent)
      out[w] <- vapply(out[w], function(v) {
        .vary_label(v, sample(c("space", "case"), 1))
      }, character(1))
    }
    .data[[cc]] <- out
    used[[cc]] <- lab
  }
  attr(.data, "value_labels") <- used
  .data
}

# Agreement labels for k response options
.agreement_labels <- function(k) {
  switch(
    as.character(k),
    "4" = c("Strongly disagree", "Disagree", "Agree", "Strongly agree"),
    "5" = c("Strongly disagree", "Disagree", "Neither agree nor disagree",
            "Agree", "Strongly agree"),
    "7" = c("Strongly disagree", "Disagree", "Somewhat disagree",
            "Neither agree nor disagree", "Somewhat agree", "Agree",
            "Strongly agree"),
    {
      lab <- as.character(seq_len(k))
      lab[1] <- "1 (Strongly disagree)"
      lab[k] <- paste0(k, " (Strongly agree)")
      lab
    }
  )
}
