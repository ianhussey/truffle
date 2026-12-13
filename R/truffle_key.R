#' Answer Key for a Generated Dataset
#'
#' Returns the answer key that [truffle_likert()], [truffle_prepost()] and
#' [truffle_rt_trials()] attach to every dataset they generate. The key holds both the population values the data were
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
#'   \item{`design`}{The study design: `"factorial_between2"`,
#'     `"factorial_between"`, `"crosssectional"`, `"prepost"` (see
#'     [truffle_prepost()], whose key also has `times`, and whose `items`
#'     have a `time` column) or `"rt_trials"` (see [truffle_rt_trials()],
#'     whose key has `participants` and `outliers` instead of `items`).}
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
#'     (per condition for between-groups designs), Cronbach's alpha, and for
#'     two groups Cohen's d with a 95\% confidence interval and Student's
#'     t-test (t, df, p), or for more than two groups a one-way ANOVA (F,
#'     df1, df2, p, eta squared).}
#'   \item{`latent_means`}{Between-groups designs: the latent mean of each
#'     scale (rows) in each condition (columns).}
#'   \item{`covariates`}{If added by [truffle_demographics()]: the target
#'     and observed correlations between age and each scale's sum score.}
#'   \item{`r`}{The correlation matrix among the sample's sum scores.}
#'   \item{`seed`}{The seed passed to [truffle_likert()], or `NULL`.}
#'   \item{`versions`}{The versions of R, truffle and lavaan that generated
#'     the data (see Reproducibility).}
#' }
#'
#' @section Reproducibility:
#' The same seed gives the same data with the same versions of truffle and
#' lavaan. The simulation code of lavaan (used to generate Likert data) can
#' change between its versions, and new truffle versions may add dirt or
#' change defaults, so data generated from a seed on another computer can
#' differ. To grade students' work later, save the exercise or its answer key
#' (e.g. with [saveRDS()]; [truffle_exercise()] writes `instructor/key.rds`)
#' rather than relying on regenerating it, and compare `versions` with the
#' installed versions when you do regenerate.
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

# Versions that determine what a seed generates
.truffle_versions <- function() {
  c(R = as.character(getRversion()),
    truffle = as.character(utils::packageVersion("truffle")),
    lavaan = as.character(utils::packageVersion("lavaan")))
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
      } else if (length(condition_levels) > 2L) {
        av <- .oneway(s, g, condition_levels)
        for (nm in names(av)) row[[nm]] <- unname(av[[nm]])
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

# One-way ANOVA (equal variances) with eta squared
.oneway <- function(x, g, levels) {
  ok <- !is.na(x) & g %in% levels
  x <- x[ok]
  g <- factor(g[ok], levels = levels)
  out <- c(F = NA_real_, df1 = NA_real_, df2 = NA_real_, p = NA_real_,
           eta_sq = NA_real_)
  if (length(unique(g)) < 2 || length(x) <= nlevels(g)) {
    return(out)
  }
  fit <- stats::oneway.test(x ~ g, var.equal = TRUE)
  ss_between <- sum(tapply(x, g, function(v) length(v) * (mean(v) - mean(x))^2),
                    na.rm = TRUE)
  ss_total <- sum((x - mean(x))^2)
  c(F = unname(fit$statistic), df1 = unname(fit$parameter[1]),
    df2 = unname(fit$parameter[2]), p = fit$p.value,
    eta_sq = ss_between / ss_total)
}
