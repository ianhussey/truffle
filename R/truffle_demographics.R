#' Add Clean Demographics Columns
#'
#' This function augments a data frame with simulated demographic variables
#' (`age`, `gender`) using only clean entries. Ages are numeric values sampled
#' uniformly from `age_min` to `age_max`. Genders are sampled from the names of
#' `gender_probs` according to their probabilities.
#'
#' @param .data A data frame. Should contain an `id` column if you want `age` and
#'   `gender` placed after it.
#' @param gender_probs A **named** numeric vector giving probabilities for gender
#'   categories (e.g., `c(male = 0.30, female = 0.70)` or
#'   `c(male = .29, female = .68, nonbinary = .03)`). Will be normalized to sum to 1.
#' @param age_min,age_max Integer bounds for the uniform age draw (default 18 to 45).
#' @param age_r Optional named numeric vector of target correlations between
#'   age and scale sum scores, named by scale label (e.g., `c(X1 = .3)`), so
#'   that age is a meaningful covariate. Ages keep their uniform
#'   distribution and are assigned to participants so that the correlation is
#'   approximately the target (exact in expectation for one scale; with
#'   several scales the targets are combined assuming the scales are
#'   uncorrelated). Scales are found from the answer key added by
#'   [truffle_likert()], or else from item names like `X1_item1`. The target
#'   and observed correlations are added to the answer key as `covariates`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A data frame containing all original columns of `.data`, plus two new
#'   columns:
#'   \describe{
#'     \item{age}{Integer values sampled uniformly between \code{age_min} and \code{age_max}.}
#'     \item{gender}{Character values drawn from the names of \code{gender_probs}.}
#'   }
#'   If `id` exists, columns are ordered `id`, `age`, `gender`, then the remaining columns.
#'   If `id` is absent, `age` and `gender` are moved to the front.
#'
#' @examples
#' set.seed(123)
#' df <- data.frame(id = 1:5)
#' truffle_demographics(df, gender_probs = c(male = .4, female = .6))
#'
#' # Age as a covariate that correlates with the outcome
#' dat <- truffle_likert(n_per_condition = 100, n_items = 5, seed = 1) |>
#'   truffle_demographics(age_r = c(X1 = .4))
#' truffle_key(dat)$covariates
#'
#' @export
#' @importFrom dplyr mutate relocate
truffle_demographics <- function(
  .data,
  gender_probs = c(male = 0.29, female = 0.68, nonbinary = 0.03),
  age_min = 18L,
  age_max = 45L,
  age_r = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  if (!is.null(seed)) {
    set.seed(seed)
  }
  n <- nrow(.data)

  # ---- checks for age bounds ----
  stopifnot(is.numeric(age_min), is.numeric(age_max), age_min <= age_max)
  rng <- as.integer(seq(from = age_min, to = age_max))

  # ---- checks for gender_probs ----
  if (is.null(names(gender_probs)) || any(names(gender_probs) == "")) {
    stop(
      "`gender_probs` must be a *named* numeric vector (e.g., c(male=.3, female=.7))."
    )
  }
  if (any(gender_probs < 0)) {
    stop("`gender_probs` must be non-negative.")
  }
  if (sum(gender_probs) == 0) {
    stop("`gender_probs` must not sum to 0.")
  }
  gp <- gender_probs / sum(gender_probs)

  # ---- generate variables ----
  age_vec <- sample(rng, size = n, replace = TRUE)
  gender_vec <- sample(names(gp), size = n, replace = TRUE, prob = gp)

  # ---- age as a covariate of scale scores ----
  covariates <- NULL
  if (!is.null(age_r)) {
    if (!is.numeric(age_r) || is.null(names(age_r)) || any(abs(age_r) >= 1)) {
      stop("`age_r` must be a named numeric vector of correlations in (-1, 1).")
    }
    sums <- .scale_sums(.data)
    bad <- setdiff(names(age_r), names(sums))
    if (length(bad) > 0) {
      stop("Unknown scales in `age_r`: ", paste(bad, collapse = ", "),
           ". Available: ", paste(names(sums), collapse = ", "))
    }
    if (sum(age_r^2) >= 1) {
      stop("The squared correlations in `age_r` must sum to less than 1.")
    }
    z <- sqrt(1 - sum(age_r^2)) * stats::rnorm(n)
    for (sc in names(age_r)) {
      s_sc <- sums[[sc]]
      zs <- (s_sc - mean(s_sc, na.rm = TRUE)) / stats::sd(s_sc, na.rm = TRUE)
      zs[is.na(zs)] <- 0
      z <- z + age_r[[sc]] * zs
    }
    age_vec <- sort(age_vec)[rank(z, ties.method = "first")]
    covariates <- data.frame(
      covariate = "age",
      scale = names(age_r),
      target_r = unname(age_r),
      observed_r = vapply(names(age_r), function(sc) {
        stats::cor(age_vec, sums[[sc]], use = "complete.obs")
      }, numeric(1)),
      row.names = NULL
    )
  }

  # ---- assemble & order ----
  out <- dplyr::mutate(.data, age = age_vec, gender = gender_vec)

  if ("id" %in% names(out)) {
    out <- dplyr::relocate(out, id, .before = 1)
    out <- dplyr::relocate(out, age, .after = id)
    out <- dplyr::relocate(out, gender, .after = age)
  } else {
    # no id; place age then gender at the front
    out <- dplyr::relocate(out, age, .before = 1)
    out <- dplyr::relocate(out, gender, .after = age)
  }

  if (!is.null(covariates)) {
    key <- attr(out, "truffle_key", exact = TRUE)
    if (!is.null(key)) {
      key$covariates <- covariates
      attr(out, "truffle_key") <- key
    }
  }
  out
}

# Correctly keyed sum score per scale, from the answer key if present,
# otherwise from item names like X1_item1
.scale_sums <- function(.data) {
  key <- attr(.data, "truffle_key", exact = TRUE)
  if (!is.null(key) && all(key$items$item %in% names(.data))) {
    items <- key$items
    n_levels <- stats::setNames(as.list(key$targets$n_levels), key$targets$scale)
  } else {
    cand <- grep("^(X\\d+)_", names(.data), value = TRUE)
    if (length(cand) == 0) {
      stop("No scales found: use data from truffle_likert() or item names like X1_item1.")
    }
    items <- data.frame(item = cand, scale = sub("^(X\\d+)_.*", "\\1", cand),
                        reversed = FALSE, stringsAsFactors = FALSE)
    n_levels <- lapply(split(items$item, items$scale), function(x) 1)
  }
  .truffle_results(.data, items, n_levels)$sums
}
