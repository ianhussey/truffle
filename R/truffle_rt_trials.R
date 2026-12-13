#' Generate Trial-Level Reaction Time Data
#'
#' Simulates a reaction time task at the level of single trials, such as a
#' Stroop or flanker task: every participant does `n_trials` trials in each
#' of two within-participant conditions, presented in random order. Reaction
#' times follow a shifted lognormal distribution with participant-level
#' differences in overall speed and in the size of the effect. Some trials
#' are errors, some are anticipations (implausibly fast) and some are lapses
#' of attention (very slow), so the result depends on how trials are
#' excluded and aggregated, as with real data.
#'
#' @param n_participants Number of participants. Default 40.
#' @param n_trials Trials per condition per participant. Default 60.
#' @param condition_names Names of the two conditions; the effect is the
#'   second minus the first. Default `c("congruent", "incongruent")`.
#' @param effect_ms Mean effect in milliseconds. Default 50.
#' @param sd_effect_ms SD of the effect between participants. Default 25.
#' @param shift Non-decision time in ms (the shift of the lognormal).
#'   Default 250.
#' @param meanlog,sdlog Mean and SD of the lognormal on the log scale, for
#'   the first condition. Defaults 6 and 0.35 (median RT about 650 ms).
#' @param sd_participant SD of participants' overall speed on the log scale.
#'   Default 0.15.
#' @param p_error Proportion of error trials. Default 0.05.
#' @param p_fast Proportion of anticipations (50 to 149 ms). Default 0.01.
#' @param p_slow Proportion of lapses (2,500 to 8,000 ms). Default 0.01.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A data frame with one row per trial: `id`, `trial`, `condition`,
#'   `rt` (ms) and `correct` (1 or 0), with an answer key (see
#'   [truffle_key()]). The key's `participants` holds each participant's
#'   true effect, `outliers` the anticipation and lapse trials, and
#'   `results` the effect (the mean of participants' differences between
#'   condition means), Cohen's d_z and a paired t-test for three analysis
#'   pipelines: all trials; correct trials only; and correct trials from
#'   150 to 2,500 ms.
#' @seealso [truffle_reaction_times()] for a vector of reaction times.
#' @examples
#' rt <- truffle_rt_trials(n_participants = 20, n_trials = 40, seed = 1)
#' head(rt)
#' truffle_key(rt)$results
#' @export
truffle_rt_trials <- function(n_participants = 40,
                              n_trials = 60,
                              condition_names = c("congruent", "incongruent"),
                              effect_ms = 50,
                              sd_effect_ms = 25,
                              shift = 250,
                              meanlog = 6,
                              sdlog = 0.35,
                              sd_participant = 0.15,
                              p_error = 0.05,
                              p_fast = 0.01,
                              p_slow = 0.01,
                              seed = NULL) {
  if (!is.null(seed)) {
    set.seed(seed)
  }
  stopifnot(n_participants >= 2, n_trials >= 1,
            length(condition_names) == 2, !anyDuplicated(condition_names),
            sd_effect_ms >= 0, sdlog > 0, sd_participant >= 0)
  for (p in list(p_error, p_fast, p_slow)) {
    stopifnot(is.numeric(p), length(p) == 1, p >= 0, p <= 1)
  }
  if (p_fast + p_slow > 1) stop("`p_fast` + `p_slow` must not exceed 1.")

  speed <- stats::rnorm(n_participants, 0, sd_participant)
  effect <- stats::rnorm(n_participants, effect_ms, sd_effect_ms)
  n_per <- 2 * n_trials
  dat <- do.call(rbind, lapply(seq_len(n_participants), function(i) {
    cond <- sample(rep(condition_names, each = n_trials))
    rt <- shift + stats::rlnorm(n_per, meanlog + speed[i], sdlog) +
      ifelse(cond == condition_names[2], effect[i], 0)
    data.frame(id = i, trial = seq_len(n_per), condition = cond, rt = rt)
  }))
  n <- nrow(dat)
  dat$correct <- as.integer(stats::runif(n) >= p_error)
  u <- stats::runif(n)
  fast <- u < p_fast
  slow <- u >= p_fast & u < p_fast + p_slow
  dat$rt[fast] <- stats::runif(sum(fast), 50, 149)
  dat$rt[slow] <- stats::runif(sum(slow), 2500, 8000)
  dat$rt <- round(dat$rt)

  pipelines <- list(
    "all trials" = rep(TRUE, n),
    "correct trials" = dat$correct == 1,
    "correct trials, 150-2500 ms" = dat$correct == 1 & dat$rt >= 150 & dat$rt <= 2500
  )
  results <- do.call(rbind, lapply(names(pipelines), function(nm) {
    .rt_effect(dat[pipelines[[nm]], , drop = FALSE], condition_names, nm)
  }))
  rownames(results) <- NULL

  attr(dat, "truffle_key") <- list(
    design = "rt_trials",
    n = c(participants = as.integer(n_participants)),
    targets = data.frame(effect_ms = effect_ms, sd_effect_ms = sd_effect_ms,
                         n_trials = as.integer(n_trials), p_error = p_error,
                         p_fast = p_fast, p_slow = p_slow),
    participants = data.frame(id = seq_len(n_participants),
                              true_effect = effect),
    outliers = data.frame(row = c(which(fast), which(slow)),
                          type = rep(c("fast", "slow"), c(sum(fast), sum(slow)))),
    results = results,
    seed = seed,
    versions = .truffle_versions()
  )
  dat
}

# Effect from trial-level data: per-participant condition means, then the
# mean difference, d_z and a paired t-test
.rt_effect <- function(d, conds, label) {
  m <- tapply(d$rt, list(d$id, factor(d$condition, levels = conds)), mean)
  m <- m[stats::complete.cases(m), , drop = FALSE]
  diff <- m[, 2] - m[, 1]
  tt <- if (length(diff) > 1) stats::t.test(diff) else NULL
  out <- data.frame(pipeline = label, n_trials = nrow(d),
                    n_participants = length(diff))
  out[[paste0("mean_", conds[1])]] <- mean(m[, 1])
  out[[paste0("mean_", conds[2])]] <- mean(m[, 2])
  out$effect_ms <- mean(diff)
  out$d_z <- mean(diff) / stats::sd(diff)
  out$t <- if (is.null(tt)) NA_real_ else unname(tt$statistic)
  out$df <- if (is.null(tt)) NA_real_ else unname(tt$parameter)
  out$p <- if (is.null(tt)) NA_real_ else tt$p.value
  out
}
