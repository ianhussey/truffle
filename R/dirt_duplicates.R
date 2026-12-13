#' Add Duplicate Rows
#'
#' Adds duplicated rows to a data frame, for teaching deduplication. Three
#' kinds of duplicate are supported:
#' \itemize{
#'   \item \strong{exact}: a copy of the row (`prop`);
#'   \item \strong{near}: a resubmission by the same participant, with a few
#'     answers changed (`prop_near`). Exact-row deduplication will not catch
#'     these; the student has to deduplicate on the id and decide which
#'     version to keep;
#'   \item \strong{partial}: an earlier, abandoned attempt, in which the later
#'     columns are missing (`prop_partial`). The complete version should
#'     usually be kept.
#' }
#'
#' Near and partial duplicates keep every column in `keep_cols` (by default
#' `id` and `condition`, where present) identical to the original row.
#' Numeric columns in a near duplicate change by plus or minus 1, kept
#' within the column's observed range.
#'
#' @param .data A data frame.
#' @param prop Numeric in \eqn{[0,1]}. Proportion of rows to duplicate
#'   exactly. Default 0.05.
#' @param replace Logical. If `TRUE`, a row can be duplicated more than once.
#'   Default `TRUE`.
#' @param prop_near Numeric in \eqn{[0,1]}. Proportion of rows that get a near
#'   duplicate. Default 0.
#' @param prop_partial Numeric in \eqn{[0,1]}. Proportion of rows that get a
#'   partial duplicate. Default 0.
#' @param p_change Numeric in \eqn{(0,1]}. In a near duplicate, the proportion
#'   of changeable cells that change. Default 0.2.
#' @param keep_cols Character vector of columns never altered in near or
#'   partial duplicates. Default `c("id", "condition")`.
#' @param by_condition Optional named numeric vector of relative weights per
#'   condition, e.g. `c(control = 1, treatment = 3)`, so duplicates come
#'   mostly from some conditions and bias the group means if left in.
#'   Requires a `condition` column.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the duplicated rows added. If an `id` column is
#'   present, rows are sorted by `id`. The attribute `"duplicates"` is a data
#'   frame with one row per added row, giving its `row` in the output, the
#'   `source_row` it copies in `.data`, and its `type` (`"exact"`, `"near"`
#'   or `"partial"`).
#' @examples
#' set.seed(123)
#' df <- data.frame(id = 1:10, X1_item1 = sample(1:7, 10, TRUE),
#'                  X1_item2 = sample(1:7, 10, TRUE))
#' dirt_duplicates(df, prop = 0.2)
#'
#' # Resubmissions and abandoned attempts
#' out <- dirt_duplicates(df, prop = 0, prop_near = 0.2, prop_partial = 0.2,
#'                        seed = 1)
#' out
#' attr(out, "duplicates")
#' @export
#' @importFrom dplyr bind_rows arrange
dirt_duplicates <- function(
  .data,
  prop = 0.05,
  replace = TRUE,
  prop_near = 0,
  prop_partial = 0,
  p_change = 0.2,
  keep_cols = c("id", "condition"),
  by_condition = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  for (p in list(prop, prop_near, prop_partial)) {
    stopifnot(is.numeric(p), length(p) == 1, p >= 0, p <= 1)
  }
  stopifnot(is.numeric(p_change), length(p_change) == 1, p_change > 0, p_change <= 1)
  if (!is.null(seed)) {
    set.seed(seed)
  }

  n <- nrow(.data)
  if (n == 0) {
    return(.data)
  }
  n_exact <- ceiling(n * prop)
  n_near <- ceiling(n * prop_near)
  n_partial <- ceiling(n * prop_partial)

  free_cols <- setdiff(names(.data), keep_cols)
  w <- .condition_weights(.data, by_condition)
  pick <- function(size, replace) {
    if (is.null(w)) {
      sample(seq_len(n), size = size, replace = replace)
    } else {
      sample(seq_len(n), size = size, replace = replace, prob = w)
    }
  }

  pieces <- list()
  log <- list()

  # exact copies
  if (n_exact > 0) {
    idx <- pick(n_exact, replace)
    pieces$exact <- .data[idx, , drop = FALSE]
    log$exact <- data.frame(source_row = idx, type = "exact")
  }

  # near duplicates: a few answers changed
  if (n_near > 0 && length(free_cols) > 0) {
    idx <- pick(n_near, n_near > n || !is.null(w))
    near <- .data[idx, , drop = FALSE]
    num_cols <- free_cols[vapply(.data[free_cols], is.numeric, logical(1))]
    other_cols <- setdiff(free_cols, num_cols)
    for (i in seq_len(n_near)) {
      changed <- FALSE
      for (cc in num_cols) {
        if (runif(1) < p_change && !is.na(near[[cc]][i])) {
          rng <- range(.data[[cc]], na.rm = TRUE)
          v <- near[[cc]][i] + sample(c(-1, 1), 1)
          if (v < rng[1] || v > rng[2]) v <- near[[cc]][i] - (v - near[[cc]][i])
          if (v >= rng[1] && v <= rng[2]) {
            near[[cc]][i] <- v
            changed <- TRUE
          }
        }
      }
      for (cc in other_cols) {
        if (runif(1) < p_change / 2) {
          pool <- unique(stats::na.omit(.data[[cc]]))
          if (length(pool) > 1) {
            near[[cc]][i] <- sample(pool, 1)
            changed <- TRUE
          }
        }
      }
      # make sure every near duplicate differs somewhere
      if (!changed && length(num_cols) > 0) {
        cc <- sample(num_cols, 1)
        if (!is.na(near[[cc]][i])) {
          rng <- range(.data[[cc]], na.rm = TRUE)
          v <- near[[cc]][i] + 1
          near[[cc]][i] <- if (v <= rng[2]) v else near[[cc]][i] - 1
        }
      }
    }
    pieces$near <- near
    log$near <- data.frame(source_row = idx, type = "near")
  }

  # partial duplicates: later columns missing
  if (n_partial > 0 && length(free_cols) > 0) {
    idx <- pick(n_partial, n_partial > n || !is.null(w))
    partial <- .data[idx, , drop = FALSE]
    for (i in seq_len(n_partial)) {
      # answered the first k free columns, then stopped
      k <- sample(0:max(0, length(free_cols) - 1), 1)
      drop <- free_cols[seq_along(free_cols) > k]
      for (cc in drop) {
        partial[[cc]][i] <- NA
      }
    }
    pieces$partial <- partial
    log$partial <- data.frame(source_row = idx, type = "partial")
  }

  if (length(pieces) == 0) {
    return(.data)
  }

  added <- dplyr::bind_rows(pieces)
  log <- do.call(rbind, unname(log))
  out <- dplyr::bind_rows(.data, added)
  tag <- c(rep(NA_integer_, n), seq_len(nrow(added)))

  if ("id" %in% colnames(out)) {
    # stable sort keeps the original before its duplicates
    ord <- order(out$id, method = "radix")
    out <- out[ord, , drop = FALSE]
    tag <- tag[ord]
  }
  rownames(out) <- NULL

  pos <- which(!is.na(tag))
  log <- log[tag[pos], , drop = FALSE]
  attr(out, "duplicates") <- data.frame(
    row = pos,
    source_row = log$source_row,
    type = log$type,
    row.names = NULL
  )
  out
}
