#' Add Careless Responders
#'
#' Replaces the item responses of a proportion of participants with
#' careless response patterns, as produced by inattentive participants or
#' bots. Careless responses weaken (or, if concentrated in one condition,
#' distort) the effects in the data, so whether they are found and excluded
#' changes the answer.
#'
#' Patterns (sampled per careless participant from `types`):
#' \itemize{
#'   \item `"straightline"`: the same response to every item (often the
#'     first or last option);
#'   \item `"midpoint"`: the middle response option to every item;
#'   \item `"alternate"`: alternating responses, e.g. 1, 7, 1, 7;
#'   \item `"random"`: uniformly random responses.
#' }
#'
#' @param .data A data frame.
#' @param prop Proportion of participants (rows) who respond carelessly.
#'   Default 0.05.
#' @param types Character vector of patterns to sample from. Default all four.
#' @param cols Optional character vector of item columns. If `NULL`, the
#'   items in the answer key from [truffle_likert()] are used, or else columns
#'   matching `col_pattern`.
#' @param col_pattern Regular expression selecting item columns when `cols`
#'   is `NULL` and there is no answer key. Default `"^X"`.
#' @param by_condition Optional named numeric vector of relative weights per
#'   condition, e.g. `c(control = 1, treatment = 3)`, to make careless
#'   responding more common in some conditions. Requires a `condition`
#'   column.
#' @param time_col Optional name of a numeric column (e.g., a completion time)
#'   that is shortened to 15 to 40 percent of its value for careless
#'   participants, as speeding usually comes with careless responding.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the careless responses. The attribute `"careless"`
#'   is a data frame giving the `row` and `type` of each careless
#'   participant.
#' @seealso [dirt_checks()] to add attention checks that careless
#'   participants tend to fail.
#' @examples
#' dat <- truffle_likert(n_per_condition = 50, n_items = c(5, 5), seed = 1)
#' messy <- dirt_careless(dat, prop = 0.1, seed = 1)
#' head(attr(messy, "careless"))
#'
#' # Careless responding concentrated in the treatment group biases d
#' biased <- dirt_careless(dat, prop = 0.2, types = "midpoint",
#'                         by_condition = c(control = 1, treatment = 4),
#'                         seed = 1)
#' truffle_check(dat)$cohens_d
#' truffle_check(biased)$cohens_d
#' @export
dirt_careless <- function(
  .data,
  prop = 0.05,
  types = c("straightline", "midpoint", "alternate", "random"),
  cols = NULL,
  col_pattern = "^X",
  by_condition = NULL,
  time_col = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  stopifnot(is.numeric(prop), length(prop) == 1, prop >= 0, prop <= 1)
  types <- match.arg(types, several.ok = TRUE)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  info <- .item_info(.data, cols, col_pattern)
  w <- .condition_weights(.data, by_condition)
  n <- nrow(.data)
  k <- round(prop * n)
  if (k == 0 || nrow(info) == 0) {
    attr(.data, "careless") <- data.frame(row = integer(0), type = character(0))
    return(.data)
  }

  rows <- sample.int(n, k, prob = w)
  rows <- sort(rows)
  type <- sample(types, k, replace = TRUE)
  lv <- info$n_levels

  for (j in seq_len(k)) {
    i <- rows[j]
    m <- nrow(info)
    vals <- switch(
      type[j],
      straightline = {
        v <- sample(c(1, max(lv), sample.int(max(lv), 1)), 1, prob = c(.4, .4, .2))
        pmin(v, lv)
      },
      midpoint = ceiling((lv + 1) / 2),
      alternate = {
        hi <- rep_len(c(TRUE, FALSE), m)
        if (runif(1) < .5) hi <- !hi
        ifelse(hi, lv, 1)
      },
      random = vapply(lv, function(x) sample.int(x, 1), numeric(1))
    )
    for (c_i in seq_len(m)) {
      cc <- info$item[c_i]
      x <- .data[[cc]]
      .data[[cc]][i] <- if (is.character(x)) as.character(vals[c_i]) else vals[c_i]
    }
    if (!is.null(time_col)) {
      .data[[time_col]][i] <- round(.data[[time_col]][i] * stats::runif(1, .15, .4))
    }
  }

  attr(.data, "careless") <- data.frame(row = rows, type = type)
  .data
}

# Item columns and their number of response options: from the answer key if
# present, otherwise from `cols` / `col_pattern` and the observed maximum
.item_info <- function(.data, cols = NULL, col_pattern = "^X") {
  key <- attr(.data, "truffle_key", exact = TRUE)
  if (is.null(cols) && !is.null(key) && all(key$items$item %in% names(.data))) {
    lv <- stats::setNames(key$targets$n_levels, key$targets$scale)
    return(data.frame(item = key$items$item,
                      n_levels = unname(lv[key$items$scale]),
                      stringsAsFactors = FALSE))
  }
  if (is.null(cols)) {
    cols <- grep(col_pattern, names(.data), value = TRUE)
  }
  bad <- setdiff(cols, names(.data))
  if (length(bad) > 0) {
    stop("Columns not found in `.data`: ", paste(bad, collapse = ", "))
  }
  lv <- vapply(cols, function(cc) {
    x <- suppressWarnings(as.numeric(as.character(.data[[cc]])))
    m <- suppressWarnings(max(x, na.rm = TRUE))
    if (!is.finite(m)) 1 else m
  }, numeric(1))
  data.frame(item = cols, n_levels = unname(lv), stringsAsFactors = FALSE)
}

# Row weights from relative weights per condition
.condition_weights <- function(.data, by_condition) {
  if (is.null(by_condition)) {
    return(NULL)
  }
  if (!"condition" %in% names(.data)) {
    stop("`by_condition` needs a `condition` column.")
  }
  if (!is.numeric(by_condition) || is.null(names(by_condition)) ||
      any(by_condition < 0)) {
    stop("`by_condition` must be a named vector of non-negative weights.")
  }
  w <- unname(by_condition[as.character(.data$condition)])
  w[is.na(w)] <- 1
  if (sum(w) == 0) {
    stop("`by_condition` gives every row a weight of 0.")
  }
  w
}
