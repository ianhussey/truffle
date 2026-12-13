#' Generate Likert-Scale Data for Pre-Post and Mixed Designs
#'
#' Simulates item-level Likert data measured twice (e.g., before and after an
#' intervention) for one group (a pre-post design) or for two or more groups
#' (a mixed design, e.g. a 2 x 2 randomized controlled trial with condition
#' between and time within participants). The data are in wide format, with
#' one column per item and time point (e.g., `X1_item1_pre`,
#' `X1_item1_post`), so students may need to reshape them.
#'
#' Latent scores are correlated across time (`r_prepost`) as well as across
#' scales (`r_among_outcomes`). All groups have latent mean 0 at the first
#' time point; at the second, the first condition changes by `d_time` and
#' every other condition by `d_time + approx_d_change`, so
#' `approx_d_change` is the condition-by-time interaction.
#'
#' @param n_per_condition Participants per condition: one number for all
#'   conditions, or one per condition.
#' @param n_items Integer vector (length K): items per scale (each >= 2).
#' @param n_levels Number of response options, scalar or length K. Default 7.
#' @param alpha Target Cronbach's alpha per scale, scalar or length K.
#'   Default 0.70.
#' @param r_among_outcomes Latent correlation among scales (a single value
#'   or a K x K matrix). Default 0.30.
#' @param r_prepost Latent correlation of each scale with itself across time
#'   (test-retest). Default 0.50.
#' @param approx_d_change Numeric scalar or length K. Extra latent change
#'   (in SD units) in every condition after the first, relative to the
#'   first. Ignored with one condition. Default 0.50.
#' @param d_time Numeric scalar or length K. Latent change from the first to
#'   the second time point in the first condition. Default `NULL`: 0.5 with
#'   one condition (so a pre-post design has an effect), else 0.
#' @param condition_names Condition names. One name gives a single-group
#'   pre-post design. Default `c("control", "treatment")`.
#' @param time_names Names of the two time points, used as column suffixes.
#'   Default `c("pre", "post")`.
#' @param prefixes Item prefixes per scale. Default `X1_item`, `X2_item`, ...
#' @param reverse_items Optional reverse-keyed items: a single whole number
#'   (that many random items per scale) or item names without the time
#'   suffix (e.g., `"X1_item2"`). The same items are reversed at both time
#'   points.
#' @param response_shift Shift of all responses before discretization, for
#'   floor or ceiling effects; see [truffle_likert()]. Default 0.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A data frame with `id`, `condition` (when there are two or more
#'   conditions) and the item columns for each time point, with an answer
#'   key (see [truffle_key()]). The key's `results` hold, per scale, N, the
#'   mean and SD per condition and time point, Cronbach's alpha at each time
#'   point, and the correlation of sum scores across time. With one
#'   condition they hold the mean change, Cohen's d_z and a paired t-test;
#'   with two, Cohen's d and Student's t-test comparing the change scores
#'   between conditions (the condition-by-time interaction); with more, a
#'   one-way ANOVA of the change scores.
#' @examples
#' # single-group pre-post
#' pp <- truffle_prepost(n_per_condition = 60, n_items = 5,
#'                       condition_names = "students", seed = 1)
#' head(pp)
#' truffle_key(pp)$results
#'
#' # 2 x 2 mixed design (RCT)
#' rct <- truffle_prepost(n_per_condition = 50, n_items = c(5, 4),
#'                        approx_d_change = 0.6, seed = 1)
#' truffle_key(rct)$results[, c("scale", "d", "t", "p")]
#' @export
truffle_prepost <- function(n_per_condition = 100,
                            n_items,
                            n_levels = 7,
                            alpha = 0.70,
                            r_among_outcomes = 0.30,
                            r_prepost = 0.50,
                            approx_d_change = 0.50,
                            d_time = NULL,
                            condition_names = c("control", "treatment"),
                            time_names = c("pre", "post"),
                            prefixes = NULL,
                            reverse_items = NULL,
                            response_shift = 0,
                            seed = NULL) {
  if (!is.null(seed)) {
    set.seed(seed)
  }
  K <- length(n_items)
  stopifnot(K >= 1, all(n_items >= 2))
  if (length(time_names) != 2L || anyDuplicated(time_names)) {
    stop("`time_names` must be two distinct names.")
  }
  if (!is.numeric(r_prepost) || length(r_prepost) != 1L ||
      abs(r_prepost) >= 1) {
    stop("`r_prepost` must be a single number in (-1, 1).")
  }
  k_groups <- length(condition_names)
  if (k_groups < 1L || anyDuplicated(condition_names)) {
    stop("`condition_names` must hold one or more distinct names.")
  }
  n_vec <- if (length(n_per_condition) == 1L) {
    rep(as.integer(n_per_condition), k_groups)
  } else if (length(n_per_condition) == k_groups) {
    as.integer(n_per_condition)
  } else {
    stop("`n_per_condition` must be a single number or one per condition.")
  }
  if (any(n_vec < 3L)) {
    stop("Every condition needs at least 3 participants.")
  }
  if (is.null(prefixes)) {
    prefixes <- paste0("X", seq_len(K), "_item")
  }
  if (length(prefixes) != K) stop("`prefixes` must have length K = ", K, ".")
  lenK <- function(x, nm) {
    if (length(x) == 1L) return(rep(x, K))
    if (length(x) == K) return(x)
    stop("`", nm, "` must be scalar or length K = ", K, ".")
  }
  if (is.null(d_time)) d_time <- if (k_groups == 1L) 0.5 else 0
  d_time <- lenK(d_time, "d_time")
  d_change <- lenK(approx_d_change, "approx_d_change")
  n_levels_vec <- as.integer(lenK(n_levels, "n_levels"))
  alpha_vec <- lenK(alpha, "alpha")
  shift_vec <- lenK(response_shift, "response_shift")
  labels <- .scale_label(prefixes)

  R_scale <- if (is.matrix(r_among_outcomes)) {
    r_among_outcomes
  } else {
    m <- matrix(r_among_outcomes, K, K)
    diag(m) <- 1
    m
  }
  if (!identical(dim(R_scale), c(K, K))) {
    stop("A matrix `r_among_outcomes` must be K x K.")
  }
  R <- kronecker(matrix(c(1, r_prepost, r_prepost, 1), 2), R_scale)

  tmp_prefix <- c(paste0("T1", seq_len(K), "item"), paste0("T2", seq_len(K), "item"))
  factors <- c(paste0("T1", seq_len(K), "lat"), paste0("T2", seq_len(K), "lat"))
  mod <- .make_lavaan_kfactor_corr(
    n_items = rep(n_items, 2), alpha = rep(alpha_vec, 2),
    factors = factors, prefixes = tmp_prefix, corr_latent = R
  )

  mean_mat <- matrix(0, K, 2 * k_groups)
  liks <- vector("list", k_groups)
  for (g in seq_len(k_groups)) {
    post <- d_time + if (g > 1L) d_change else 0
    mean_mat[, 2 * g] <- post
    means_g <- paste0(factors, " ~ ", c(rep(0, K), post), "*1", collapse = "\n")
    cont <- lavaan::simulateData(paste(mod, means_g, sep = "\n"),
                                 sample.nobs = n_vec[g])
    pieces <- list()
    for (t in 1:2) {
      for (k in seq_len(K)) {
        tmp <- paste0(tmp_prefix[(t - 1) * K + k], seq_len(n_items[k]))
        lik <- .continuous_to_likert_by_condition(
          cont[tmp], n_levels = n_levels_vec[k], ordered = FALSE,
          method = "fixed", mu_ref = -shift_vec[k], sd_ref = 1
        )
        names(lik) <- paste0(prefixes[k], seq_len(n_items[k]), "_", time_names[t])
        pieces[[length(pieces) + 1]] <- lik
      }
    }
    liks[[g]] <- dplyr::bind_cols(pieces)
    liks[[g]]$condition <- condition_names[g]
  }
  dat <- dplyr::bind_rows(liks)
  dat$id <- seq_len(nrow(dat))
  dat <- dat[c("id", "condition", setdiff(names(dat), c("id", "condition")))]
  if (k_groups == 1L) dat$condition <- NULL

  # item map, with reverse-keyed items
  base_items <- unlist(lapply(seq_len(K), function(k) paste0(prefixes[k], seq_len(n_items[k]))))
  base_scale <- rep(labels, n_items)
  rev_base <- character(0)
  if (!is.null(reverse_items)) {
    if (is.numeric(reverse_items)) {
      if (length(reverse_items) != 1L || reverse_items < 0 ||
          reverse_items != round(reverse_items) || any(reverse_items >= n_items)) {
        stop("A numeric `reverse_items` must be a whole number smaller than ",
             "the number of items per scale.")
      }
      rev_base <- unlist(lapply(labels, function(l) {
        b <- base_items[base_scale == l]
        if (reverse_items == 0) character(0) else sample(b, reverse_items)
      }), use.names = FALSE)
    } else {
      bad <- setdiff(reverse_items, base_items)
      if (length(bad)) stop("Unknown items in `reverse_items`: ", paste(bad, collapse = ", "))
      rev_base <- reverse_items
    }
  }
  items <- data.frame(
    item = c(paste0(base_items, "_", time_names[1]), paste0(base_items, "_", time_names[2])),
    scale = rep(base_scale, 2),
    time = rep(time_names, each = length(base_items)),
    reversed = rep(base_items %in% rev_base, 2),
    stringsAsFactors = FALSE
  )
  lv <- stats::setNames(n_levels_vec, labels)
  for (i in which(items$reversed)) {
    dat[[items$item[i]]] <- (lv[[items$scale[i]]] + 1L) - dat[[items$item[i]]]
  }

  targets <- data.frame(scale = labels, prefix = prefixes,
                        n_items = as.integer(n_items), n_levels = n_levels_vec,
                        alpha = alpha_vec, d_time = d_time,
                        stringsAsFactors = FALSE)
  if (k_groups > 1L) targets$approx_d_change <- d_change
  targets$r_prepost <- r_prepost
  if (any(shift_vec != 0)) targets$response_shift <- shift_vec
  dimnames(R_scale) <- list(labels, labels)
  dimnames(mean_mat) <- list(labels, paste0(rep(condition_names, each = 2), "_",
                                            rep(time_names, k_groups)))
  res <- .prepost_results(dat, items, lv,
                          if (k_groups > 1L) condition_names else NULL,
                          time_names)
  attr(dat, "truffle_key") <- list(
    design = "prepost",
    n = stats::setNames(n_vec, condition_names),
    targets = targets,
    target_r = R_scale,
    items = items,
    results = res$results,
    r = res$r,
    seed = seed,
    versions = .truffle_versions(),
    latent_means = mean_mat,
    times = time_names
  )
  dat
}

# Results for pre-post and mixed designs
.prepost_results <- function(.data, items, n_levels, condition_levels,
                             time_names) {
  it <- items
  it$scale <- paste0(items$scale, "\r", items$time)
  nl <- as.list(n_levels[items$scale])
  names(nl) <- it$scale
  sums <- .truffle_results(.data, it, nl)$sums
  g <- if (is.null(condition_levels)) NULL else as.character(.data$condition)
  rows <- list()
  for (sc in unique(items$scale)) {
    pre <- sums[[paste0(sc, "\r", time_names[1])]]
    post <- sums[[paste0(sc, "\r", time_names[2])]]
    change <- post - pre
    ok <- !is.na(change)
    row <- data.frame(scale = sc, n = sum(ok))
    groups <- if (is.null(g)) list(all = rep(TRUE, length(pre))) else
      stats::setNames(lapply(condition_levels, function(l) g == l), condition_levels)
    for (gn in names(groups)) {
      sel <- groups[[gn]] & ok
      suffix <- if (is.null(g)) "" else paste0(gn, "_")
      if (!is.null(g)) row[[paste0("n_", gn)]] <- sum(sel)
      for (tt in 1:2) {
        v <- if (tt == 1) pre else post
        row[[paste0("mean_", suffix, time_names[tt])]] <- mean(v[sel])
        row[[paste0("sd_", suffix, time_names[tt])]] <- stats::sd(v[sel])
      }
    }
    if (is.null(g)) {
      tt <- stats::t.test(change[ok])
      row$mean_change <- mean(change[ok])
      row$sd_change <- stats::sd(change[ok])
      row$d_z <- row$mean_change / row$sd_change
      row$t <- unname(tt$statistic)
      row$df <- unname(tt$parameter)
      row$p <- tt$p.value
    } else if (length(condition_levels) == 2L) {
      dt <- .d_and_t(change, g, condition_levels)
      for (nm in names(dt)) row[[nm]] <- unname(dt[[nm]])
    } else {
      av <- .oneway(change, g, condition_levels)
      for (nm in names(av)) row[[nm]] <- unname(av[[nm]])
    }
    sel_items <- items$scale == sc
    for (tt in 1:2) {
      X <- .data[items$item[sel_items & items$time == time_names[tt]]]
      rv <- items$reversed[sel_items & items$time == time_names[tt]]
      X <- as.data.frame(lapply(X, function(v) suppressWarnings(as.numeric(as.character(v)))))
      for (j in which(rv)) X[[j]] <- (n_levels[[sc]] + 1) - X[[j]]
      row[[paste0("alpha_", time_names[tt])]] <- .cronbach_alpha(X)
    }
    row$r_prepost <- stats::cor(pre, post, use = "complete.obs")
    rows[[sc]] <- row
  }
  results <- do.call(rbind, unname(rows))
  rownames(results) <- NULL
  pre_sums <- as.data.frame(sums[paste0(unique(items$scale), "\r", time_names[1])])
  names(pre_sums) <- unique(items$scale)
  r <- stats::cor(pre_sums, use = "pairwise.complete.obs")
  list(results = results, r = r)
}
