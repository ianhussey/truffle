#' Answer Key for a Generated Dataset
#'
#' Returns the answer key that [truffle_likert()] attaches to every dataset it
#' generates. The key holds both the population values the data were
#' generated from and the results a perfect analysis of this exact clean
#' dataset gives, so students' answers can be checked against it.
#'
#' The key is stored as the attribute `"truffle_key"`. Most dplyr verbs keep
#' it, but some operations (e.g., `rbind()`, `dplyr::bind_rows()`, writing
#' to and reading from a file) drop it, so extract it with `truffle_key()`
#' right after generating the data.
#'
#' @param .data A data frame returned by [truffle_likert()] (possibly piped
#'   through other `truffle_` or `dirt_` functions), or the list it returns
#'   when `return_continuous = TRUE`.
#'
#' @return A list with:
#' \describe{
#'   \item{`design`}{The study design.}
#'   \item{`n`}{Named integer vector: the number of participants per
#'     condition, or the total N for cross-sectional data.}
#'   \item{`targets`}{A data frame with one row per scale: the scale label,
#'     item prefix, number of items, number of response options, target
#'     Cronbach's alpha, and (between-groups designs) the approximate latent
#'     Cohen's d.}
#'   \item{`target_r`}{The latent correlation matrix among scales.}
#'   \item{`items`}{A data frame with one row per item: the item column, its
#'     scale, and whether it is reverse-keyed.}
#'   \item{`results`}{A data frame with one row per scale with the results
#'     for this sample, computed on correctly keyed sum scores: N, M and SD
#'     (per condition for between-groups designs), Cohen's d with a 95\%
#'     confidence interval, Student's t-test (t, df, p), and Cronbach's
#'     alpha.}
#'   \item{`r`}{The correlation matrix among the sample's sum scores.}
#'   \item{`seed`}{The seed passed to [truffle_likert()], or `NULL`.}
#' }
#'
#' @seealso [truffle_check()] to recompute the main results from a dataset.
#' @examples
#' dat <- truffle_likert(n_per_condition = 50, n_items = c(5, 4),
#'                       reverse_items = 1, seed = 1)
#' key <- truffle_key(dat)
#' key$targets
#' key$items
#' key$results
#' @export
truffle_key <- function(.data) {
  if (is.list(.data) && !is.data.frame(.data) && !is.null(.data$dat_lik)) {
    .data <- .data$dat_lik
  }
  key <- attr(.data, "truffle_key", exact = TRUE)
  if (is.null(key)) {
    stop(
      "No answer key found. The \"truffle_key\" attribute is added by ",
      "truffle_likert() and can be dropped by some operations (e.g., ",
      "bind_rows() or writing to a file); call truffle_key() on the data ",
      "right after generating it."
    )
  }
  key
}

# Scale label from an item prefix: "X1_item" -> "X1"
.scale_label <- function(prefix) {
  lab <- sub("_?item_?$", "", prefix)
  ifelse(nchar(lab) == 0, prefix, lab)
}

# Cronbach's alpha from a numeric data frame or matrix of items
.cronbach_alpha <- function(items) {
  items <- as.matrix(items)
  items <- items[stats::complete.cases(items), , drop = FALSE]
  k <- ncol(items)
  if (k < 2 || nrow(items) < 2) {
    return(NA_real_)
  }
  total_var <- stats::var(rowSums(items))
  if (total_var == 0) {
    return(NA_real_)
  }
  (k / (k - 1)) * (1 - sum(apply(items, 2, stats::var)) / total_var)
}

# Cohen's d (group 2 minus group 1, pooled SD), its 95% CI, and Student's t
.d_and_t <- function(x, g, levels) {
  ok <- !is.na(x) & !is.na(g)
  x1 <- x[ok & g == levels[1]]
  x2 <- x[ok & g == levels[2]]
  n1 <- length(x1)
  n2 <- length(x2)
  out <- c(d = NA_real_, d_ci_lower = NA_real_, d_ci_upper = NA_real_,
           t = NA_real_, df = NA_real_, p = NA_real_)
  if (n1 < 2 || n2 < 2) {
    return(out)
  }
  sp <- sqrt(((n1 - 1) * stats::var(x1) + (n2 - 1) * stats::var(x2)) /
    (n1 + n2 - 2))
  d <- (mean(x2) - mean(x1)) / sp
  se_d <- sqrt((n1 + n2) / (n1 * n2) + d^2 / (2 * (n1 + n2)))
  tt <- stats::t.test(x2, x1, var.equal = TRUE)
  c(d = d, d_ci_lower = d - stats::qnorm(.975) * se_d,
    d_ci_upper = d + stats::qnorm(.975) * se_d,
    t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value)
}

# Results for a dataset, given an item map (item, scale, reversed), the
# response range per scale, and (optionally) a condition column
.truffle_results <- function(.data, items, n_levels, condition = NULL,
                             condition_levels = NULL) {
  scales <- unique(items$scale)
  sums <- list()
  rows <- list()
  for (sc in scales) {
    it <- items[items$scale == sc, , drop = FALSE]
    X <- as.data.frame(lapply(.data[it$item], function(v) {
      suppressWarnings(as.numeric(as.character(v)))
    }))
    k_levels <- n_levels[[sc]]
    for (j in which(it$reversed)) {
      X[[j]] <- (k_levels + 1) - X[[j]]
    }
    s <- rowSums(X)
    sums[[sc]] <- s
    row <- data.frame(scale = sc, n = sum(!is.na(s)))
    if (!is.null(condition)) {
      g <- as.character(.data[[condition]])
      for (i in seq_along(condition_levels)) {
        lv <- condition_levels[i]
        row[[paste0("n_", lv)]] <- sum(!is.na(s) & g == lv, na.rm = TRUE)
        row[[paste0("mean_", lv)]] <- mean(s[g == lv], na.rm = TRUE)
        row[[paste0("sd_", lv)]] <- stats::sd(s[g == lv], na.rm = TRUE)
      }
      if (length(condition_levels) == 2L) {
        dt <- .d_and_t(s, g, condition_levels)
        for (nm in names(dt)) row[[nm]] <- unname(dt[[nm]])
      }
    } else {
      row$mean <- mean(s, na.rm = TRUE)
      row$sd <- stats::sd(s, na.rm = TRUE)
    }
    row$alpha <- .cronbach_alpha(X)
    rows[[sc]] <- row
  }
  results <- do.call(rbind, unname(rows))
  rownames(results) <- NULL
  sums <- as.data.frame(sums, check.names = FALSE)
  r <- if (ncol(sums) > 1) {
    stats::cor(sums, use = "pairwise.complete.obs")
  } else {
    matrix(1, 1, 1, dimnames = list(names(sums), names(sums)))
  }
  list(results = results, r = r, sums = sums)
}
