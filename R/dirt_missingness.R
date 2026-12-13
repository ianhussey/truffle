#' Inject Missingness (Clean or Messy Encodings; MCAR, MAR or MNAR)
#'
#' Introduce missingness into columns (default: those whose names begin with
#' `"X"`; see \code{cols} and \code{col_pattern}).
#' Two modes are supported:
#' \itemize{
#'   \item \strong{Clean} (\code{dirtier = FALSE}): replaces a proportion of
#'     cells with genuine \code{NA} values (no type changes).
#'   \item \strong{Messy encodings} (\code{dirtier = TRUE}): replaces a proportion
#'     of cells with a mixture of encodings (e.g., \code{NA}, \code{"NA"}, \code{-99},
#'     \code{-999}, empty strings, \code{"missing"}). Targeted columns are coerced
#'     to \emph{character} to accommodate mixed types, which is useful for teaching data
#'     cleaning.
#' }
#'
#' Three missingness mechanisms are available via \code{mechanism}:
#' \itemize{
#'   \item \strong{MCAR} (default): every cell is equally likely to be missing.
#'   \item \strong{MAR}: missingness depends on another observed column,
#'     \code{mar_col} (e.g., older participants or one condition skip more
#'     items). Rows with higher values of \code{mar_col} (or later factor
#'     levels) are more likely to be missing.
#'   \item \strong{MNAR}: missingness depends on the missing value itself:
#'     higher values are more likely to be skipped, so ignoring it biases
#'     means downward.
#' }
#'
#' @param .data A data frame.
#' @param prop Numeric in \[0,1\]. Proportion of cells to replace
#'   in each targeted column.
#' @param dirtier Logical. If \code{FALSE}, insert genuine \code{NA}s only. If
#'   \code{TRUE}, inject mixed encodings (columns become character). Default
#'   \code{TRUE}.
#' @param pool Replacement tokens used when \code{dirtier = TRUE}. Either a
#'   vector used for every column (default
#'   \code{c(NA, "NA", -99, -999, "", "missing")}), or a named list giving
#'   different tokens per column, e.g.
#'   \code{list(age = c("prefer not to say", ""), .default = c(-99, NA))}.
#'   List elements are matched by column name; \code{.default} is used for
#'   the remaining columns (if absent, the default vector is used). Or
#'   \code{"random"}: 2 to 4 codes are drawn per dataset from a larger pool
#'   (e.g., -9, 999, \code{"."}, \code{"n/a"}, \code{"refused"}), so the
#'   codes differ between datasets. The codes used are recorded in the
#'   attribute \code{"missing_codes"}.
#' @param probs Optional numeric vector of the same length as \code{pool}
#'   giving replacement probabilities (renormalized). Only used when
#'   \code{pool} is a vector. If \code{NULL}, uses equal probabilities.
#' @param col_pattern Regular expression for selecting columns to modify
#'   (default \code{"^X"} = columns whose names start with \code{"X"}).
#'   Ignored when \code{cols} is given.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#' @param cols Optional character vector of column names to modify. Overrides
#'   \code{col_pattern}.
#' @param mechanism One of \code{"MCAR"} (default), \code{"MAR"} or
#'   \code{"MNAR"}.
#' @param mar_col For \code{mechanism = "MAR"}: name of the column that
#'   missingness depends on.
#' @param strength For MAR and MNAR: how strongly missingness depends on the
#'   ranked values. The highest-ranked row is \code{exp(strength)} times as
#'   likely to be missing as the lowest. Default 2 (about 7 times).
#'
#' @return A modified data frame:
#' \itemize{
#'   \item If \code{dirtier = FALSE}: same column types as input; \code{NA}s inserted.
#'   \item If \code{dirtier = TRUE}: targeted columns are coerced to \emph{character} and
#'         contain a mix of encodings (e.g., \code{NA}, \code{"NA"}, \code{-99}, etc.).
#' }
#'
#' @details
#' \code{round(prop * n)} cells per targeted column are replaced (where
#' \code{n} is the number of rows), chosen independently across columns.
#' For MNAR, only non-missing cells can be chosen. With \code{dirtier = FALSE}
#' and \code{mechanism = "MCAR"}, \code{missMethods::delete_MCAR()} is used,
#' as in earlier versions. Coercion to character preserves \code{NA} as
#' \code{NA_character_} while other tokens are inserted as strings.
#'
#' @examples
#' set.seed(1)
#' df <- data.frame(id = 1:6,
#'                  X1 = sample(1:5, 6, TRUE),
#'                  X2 = sample(1:5, 6, TRUE),
#'                  Y  = rnorm(6))
#'
#' # Clean MCAR: only genuine NA, numeric types preserved
#' clean <- dirt_missingness(df, prop = 0.2, dirtier = FALSE)
#'
#' # Messy encodings: columns X* become character with mixed "missing" tokens
#' messy <- dirt_missingness(df, prop = 0.2, dirtier = TRUE,
#'                           pool = c(NA, "NA", -99, ""),  # customize as needed
#'                           seed = 42)
#'
#' # Different codes in items and demographics
#' df$age <- c(23, 31, 45, 19, 27, 38)
#' dirt_missingness(df, prop = 0.3, cols = c("X1", "X2", "age"),
#'                  pool = list(age = c("prefer not to say", ""),
#'                              .default = c(-99, NA)),
#'                  seed = 1)
#'
#' # Missing not at random: high scores are skipped more often
#' dat <- data.frame(X1 = rep(1:7, 30))
#' out <- dirt_missingness(dat, prop = 0.3, dirtier = FALSE,
#'                         mechanism = "MNAR", seed = 1)
#' c(true_mean = mean(dat$X1), observed_mean = mean(out$X1, na.rm = TRUE))
#'
#' @seealso \code{\link[missMethods]{delete_MCAR}}
#' @export
#' @importFrom dplyr mutate across all_of
#' @importFrom missMethods delete_MCAR
#' @importFrom stats runif
#' @importFrom rlang %||%
dirt_missingness <- function(
  .data,
  prop = 0.05,
  dirtier = TRUE,
  pool = c(NA, "NA", -99, -999, "", "missing"),
  probs = NULL,
  cols = NULL,
  col_pattern = "^X",
  mechanism = c("MCAR", "MAR", "MNAR"),
  mar_col = NULL,
  strength = 2,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  stopifnot(is.numeric(prop), length(prop) == 1, prop >= 0, prop <= 1)
  mechanism <- match.arg(mechanism)
  if (!is.null(seed)) {
    set.seed(seed)
  }

  # ---- columns to modify ----
  if (is.null(cols)) {
    cols <- grep(col_pattern, names(.data), value = TRUE)
  } else {
    bad <- setdiff(cols, names(.data))
    if (length(bad) > 0) {
      stop("Columns not found in `.data`: ", paste(bad, collapse = ", "))
    }
  }
  if (length(cols) == 0) {
    return(.data)
  }

  n <- nrow(.data)

  # ---- MAR weights (shared across columns) ----
  .rank_weights <- function(x) {
    x <- if (is.numeric(x)) x else as.integer(factor(x))
    r <- rank(x, ties.method = "average", na.last = "keep")
    r[is.na(r)] <- mean(r, na.rm = TRUE)
    if (length(unique(r)) <= 1) return(rep(1, length(r)))
    exp(strength * (r - min(r)) / (max(r) - min(r)))
  }
  if (mechanism == "MAR") {
    if (is.null(mar_col) || !mar_col %in% names(.data)) {
      stop("For mechanism = 'MAR', `mar_col` must name a column of `.data`.")
    }
    w_mar <- .rank_weights(.data[[mar_col]])
  }

  # ---- which cells go missing in one column ----
  .pick_cells <- function(x) {
    k <- max(0L, round(prop * n))
    if (k == 0L) return(integer(0))
    if (mechanism == "MCAR") {
      return(sample.int(n, k, replace = FALSE))
    }
    if (mechanism == "MAR") {
      w <- w_mar
    } else {
      xn <- suppressWarnings(as.numeric(as.character(x)))
      if (all(is.na(xn))) xn <- as.integer(factor(x))
      w <- .rank_weights(xn)
      w[is.na(xn)] <- 0
    }
    k <- min(k, sum(w > 0))
    if (k == 0L) return(integer(0))
    sample.int(n, k, replace = FALSE, prob = w)
  }

  # ---- clean NA ----
  if (!dirtier) {
    if (mechanism == "MCAR") {
      return(missMethods::delete_MCAR(.data, p = prop, cols_mis = cols))
    }
    for (cc in cols) {
      idx <- .pick_cells(.data[[cc]])
      .data[[cc]][idx] <- NA
    }
    return(.data)
  }

  # ---- messy encodings ----
  .norm_probs <- function(probs, pool) {
    if (is.null(probs)) return(rep(1 / length(pool), length(pool)))
    stopifnot(length(probs) == length(pool))
    if (any(probs < 0)) stop("`probs` must be non-negative.")
    if (sum(probs) == 0) stop("`probs` must not sum to 0.")
    probs / sum(probs)
  }
  default_pool <- c(NA, "NA", -99, -999, "", "missing")
  if (identical(pool, "random")) {
    big <- c("NA", "-99", "-999", "-9", "999", "99", "", ".", "n/a", "N/A",
             "missing", "refused", "don't know", "NULL", " ")
    pool <- c(NA, sample(big, sample(2:4, 1)))
    probs <- NULL
  }
  if (is.list(pool)) {
    if (is.null(names(pool)) || any(names(pool) == "")) {
      stop("When `pool` is a list, every element must be named.")
    }
    pool_for <- function(cc) pool[[cc]] %||% pool[[".default"]] %||% default_pool
    probs_for <- function(cc) NULL
  } else {
    pool_for <- function(cc) pool
    probs_for <- function(cc) probs
  }

  for (cc in cols) {
    x <- .data[[cc]]
    idx <- .pick_cells(x)
    y <- as.character(x)
    if (length(idx) > 0) {
      pl <- pool_for(cc)
      pr <- .norm_probs(probs_for(cc), pl)
      repl <- sample(pl, length(idx), replace = TRUE, prob = pr)
      y[idx] <- ifelse(is.na(repl), NA_character_, as.character(repl))
    }
    .data[[cc]] <- y
  }
  attr(.data, "missing_codes") <- if (is.list(pool)) pool else pool[!is.na(pool)]
  .data
}
