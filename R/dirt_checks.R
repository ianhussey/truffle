#' Add Attention and Manipulation Checks
#'
#' Adds attention-check items and a manipulation-check question, with some
#' participants failing them, so that students have to apply exclusion
#' criteria. Participants marked as careless by [dirt_careless()] fail them
#' much more often than others, so excluding those who fail recovers the
#' effect.
#'
#' \itemize{
#'   \item \strong{Attention checks} are instructed-response items ("For this
#'     item, please select 2"), placed among the item columns and named
#'     `attention_check_1`, `attention_check_2`, ... A participant passes if
#'     the response equals the instructed value.
#'   \item \strong{Manipulation check} (between-groups data only): a column
#'     `manipulation_check` with the condition the participant reports having
#'     been in. A participant passes if it matches `condition`.
#' }
#'
#' @param .data A data frame.
#' @param n_attention Number of attention-check items. Default 2.
#' @param manipulation Logical. Add a manipulation check? Requires a
#'   `condition` column. Default `TRUE` when there is one.
#' @param p_fail Probability that an attentive participant fails each check.
#'   Default 0.03.
#' @param p_fail_careless Probability that a careless participant (from the
#'   `"careless"` attribute set by [dirt_careless()]) fails each check.
#'   Default 0.8.
#' @param cols Optional character vector of item columns among which the
#'   attention checks are placed. Defaults as in [dirt_careless()].
#' @param col_pattern Regular expression for item columns when `cols` is
#'   `NULL` and there is no answer key. Default `"^X"`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the check columns added. The attribute `"checks"`
#'   is a list with `attention` (a data frame of each check column and its
#'   instructed value) and `failed` (a logical vector, one per row: did the
#'   participant fail at least one check?).
#' @examples
#' dat <- truffle_likert(n_per_condition = 100, n_items = 6, seed = 1) |>
#'   dirt_careless(prop = 0.15, types = "midpoint",
#'                 by_condition = c(treatment = 1, control = 0), seed = 1) |>
#'   dirt_checks(seed = 1)
#' attr(dat, "checks")$attention
#' table(failed = attr(dat, "checks")$failed)
#'
#' # excluding participants who fail any check recovers the effect
#' instructed <- attr(dat, "checks")$attention$instructed
#' passed <- dat$attention_check_1 == instructed[1] &
#'   dat$attention_check_2 == instructed[2] &
#'   dat$manipulation_check == dat$condition
#' truffle_check(dat)$cohens_d
#' truffle_check(dat[passed, ])$cohens_d
#' @export
dirt_checks <- function(
  .data,
  n_attention = 2,
  manipulation = "condition" %in% names(.data),
  p_fail = 0.03,
  p_fail_careless = 0.8,
  cols = NULL,
  col_pattern = "^X",
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  stopifnot(n_attention >= 0, p_fail >= 0, p_fail <= 1,
            p_fail_careless >= 0, p_fail_careless <= 1)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  n <- nrow(.data)
  careless <- rep(FALSE, n)
  cl <- attr(.data, "careless", exact = TRUE)
  if (!is.null(cl)) careless[cl$row] <- TRUE
  p_row <- ifelse(careless, p_fail_careless, p_fail)
  failed <- rep(FALSE, n)

  info <- .item_info(.data, cols, col_pattern)
  max_lv <- if (nrow(info) > 0) max(info$n_levels) else 5
  attention <- data.frame(column = character(0), instructed = numeric(0))

  out <- .data
  for (a in seq_len(n_attention)) {
    nm <- paste0("attention_check_", a)
    target <- sample.int(max_lv, 1)
    fail <- stats::runif(n) < p_row
    vals <- rep(target, n)
    wrong <- setdiff(seq_len(max_lv), target)
    vals[fail] <- wrong[sample.int(length(wrong), sum(fail), replace = TRUE)]
    failed <- failed | fail
    out[[nm]] <- vals
    attention <- rbind(attention, data.frame(column = nm, instructed = target))
    # place it among the items
    if (nrow(info) > 1) {
      after <- sample(info$item[-nrow(info)], 1)
      others <- setdiff(names(out), nm)
      out <- out[append(others, nm, after = match(after, others))]
    }
  }

  if (isTRUE(manipulation)) {
    if (!"condition" %in% names(out)) {
      stop("A manipulation check needs a `condition` column.")
    }
    cond <- as.character(out$condition)
    lv <- unique(stats::na.omit(cond))
    fail <- stats::runif(n) < p_row
    reported <- cond
    for (i in which(fail)) {
      reported[i] <- sample(c(setdiff(lv, cond[i]), "don't know"), 1)
    }
    failed <- failed | fail
    out$manipulation_check <- reported
  }

  # keep attributes of the input (e.g., the answer key)
  for (nm in setdiff(names(attributes(.data)), c("names", "row.names", "class"))) {
    attr(out, nm) <- attr(.data, nm)
  }
  attr(out, "checks") <- list(attention = attention, failed = failed)
  out
}
