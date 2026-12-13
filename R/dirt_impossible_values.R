#' Add Impossible Values to Data
#'
#' Replaces a proportion of entries in item columns with values outside the
#' response scale, to simulate data-entry errors or invalid responses.
#'
#' The replacement values can be:
#' \itemize{
#'   \item a single value for every column (`replacement_value = 99`);
#'   \item a pool of values sampled per cell (`replacement_value = c(0, 8, 99)`);
#'   \item derived from each column's number of response options
#'     (`n_levels`): `0` (below the scale), `n_levels + 1` (just above it) and
#'     a doubled key press (`77` on a 7-point scale). Values just outside the
#'     range look plausible and are easy to miss, so they shift means if not
#'     cleaned.
#' }
#'
#' @param .data A data frame.
#' @param prop Numeric in \eqn{[0,1]}. Probability that each cell is replaced
#'   (default: 0.03).
#' @param replacement_value A value, or a vector of values to sample from
#'   (default: 99). Ignored when `n_levels` is given.
#' @param cols Optional character vector of columns to modify. If `NULL`
#'   (default), columns matching `col_pattern` are used.
#' @param col_pattern Regular expression selecting columns when `cols` is
#'   `NULL` (default `"^X"`, columns whose names start with `"X"`).
#' @param n_levels Optional number of response options: a single number for
#'   all columns, or a vector named by column. When given, replacement values
#'   are drawn from `0`, `n_levels + 1` and `n_levels * 11` for each column.
#' @param by_condition Optional named numeric vector of relative weights per
#'   condition, e.g. `c(control = 1, treatment = 3)`, so impossible values
#'   are more common in some conditions. If left in, they then shift the
#'   group difference rather than only adding noise. Requires a `condition`
#'   column.
#' @param seed Optional integer seed for reproducibility.
#'
#' @return `.data` with a random proportion of values in the selected columns
#'   replaced by impossible values.
#' @examples
#' set.seed(123)
#' df <- data.frame(
#'   id = 1:5,
#'   X1 = sample(1:5, 5, replace = TRUE),
#'   X2 = sample(1:5, 5, replace = TRUE)
#' )
#' dirt_impossible_values(df, prop = 0.2, replacement_value = 99)
#'
#' # A pool of values, and values derived from the scale length
#' dirt_impossible_values(df, prop = 0.3, replacement_value = c(0, 6, 99), seed = 1)
#' dirt_impossible_values(df, prop = 0.3, n_levels = 5, seed = 1)
#' df$condition <- c("control", "control", "treatment", "treatment", "treatment")
#' dirt_impossible_values(df, prop = 0.3, n_levels = 5,
#'                        by_condition = c(control = 0, treatment = 1), seed = 1)
#' dirt_impossible_values(df, prop = 0.3, cols = "X2",
#'                        n_levels = c(X2 = 5), seed = 1)
#' @export
#' @importFrom stats runif
dirt_impossible_values <- function(
  .data,
  prop = 0.03,
  replacement_value = 99L,
  cols = NULL,
  col_pattern = "^X",
  n_levels = NULL,
  by_condition = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  stopifnot(is.numeric(prop), length(prop) == 1, prop >= 0, prop <= 1)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  if (is.null(cols)) {
    cols <- grep(col_pattern, names(.data), value = TRUE)
  } else {
    bad <- setdiff(cols, names(.data))
    if (length(bad) > 0) {
      stop("Columns not found in `.data`: ", paste(bad, collapse = ", "))
    }
  }

  pool_for <- function(cc) {
    if (is.null(n_levels)) {
      return(replacement_value)
    }
    k <- if (length(n_levels) == 1L && is.null(names(n_levels))) {
      n_levels
    } else {
      if (cc %in% names(n_levels)) n_levels[[cc]] else NULL
    }
    if (is.null(k) || is.na(k)) {
      stop("`n_levels` has no entry for column '", cc, "'.")
    }
    c(0, k + 1, k * 11)
  }

  w <- .condition_weights(.data, by_condition)
  p_row <- if (is.null(w)) prop else pmin(1, prop * w / mean(w))
  for (cc in cols) {
    x <- .data[[cc]]
    hit <- runif(length(x)) < p_row
    pl <- pool_for(cc)
    vals <- if (length(pl) == 1L) {
      pl
    } else {
      pl[sample.int(length(pl), sum(hit), replace = TRUE)]
    }
    .data[[cc]] <- replace(x, hit, vals)
  }
  .data
}
