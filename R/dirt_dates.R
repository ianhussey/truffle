#' Add a messy date column (pipe-friendly)
#'
#' Appends a column of mixed-format dates/times to a data frame, suitable for
#' teaching data cleaning. Designed to be used inside tidy pipelines.
#'
#' @param .data A data frame.
#' @param col Name of the column to create (string or bare name). Default: "date".
#' @param start,end Character or Date; inclusive date range to sample from
#'   (defaults: "2022-01-01" .. "2025-12-31").
#' @param p_na Proportion of empty strings to inject (default 0.02).
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#' @param p_outside Proportion of non-empty dates moved outside the
#'   data-collection window (up to a year before `start` or after `end`), so
#'   students must check dates against the study period. Default 0.
#' @param p_ambiguous Proportion of non-empty dates rewritten as day/month or
#'   month/day with a day of 12 or less (e.g., `"03/04/2024"`), whose order
#'   cannot be read from the value alone. Default 0.
#' @param p_tz_shift Proportion of non-empty dates rewritten as date-times
#'   shortly before or after midnight with a UTC offset, so that the date
#'   changes when converted to UTC (e.g., `"2024-03-04T23:30:00-05:00"`).
#'   Default 0.
#' @param n_formats Optional number of formats to draw at random for this
#'   dataset (from those with non-zero probability), so different datasets
#'   mix different formats. The formats used are recorded in the attribute
#'   `"date_formats"`. Default `NULL` (all formats).
#' @param probs Optional named probabilities for formats. Names must be from:
#'   \code{c("iso","ymd_slash","dmy_slash","mdy_slash","dmy_dot","mon_d_yyyy","d_mon_yyyy","iso_datetime")}.
#'
#' @return A data frame equal to \code{.data} with the new messy date column
#'   appended. The attribute `"true_dates"` holds the intended dates as a
#'   `Date` vector (`NA` where the entry is empty), so cleaned dates can be
#'   checked.
#' @examples
#' dat <- data.frame(id = 1:10)
#' dirt_dates(dat, col = "date", seed = 42)
#'
#' # bare column names also work
#' dirt_dates(dat, date_of_testing, seed = 42)
#' # dates outside the study period, ambiguous day/month order, timezones
#' out <- dirt_dates(dat, p_outside = 0.2, p_ambiguous = 0.3, p_tz_shift = 0.2,
#'                   seed = 1)
#' out
#' attr(out, "true_dates")
#' @export
#' @importFrom dplyr mutate
#' @importFrom rlang ensym :=
#' @importFrom stats runif
dirt_dates <- function(
  .data,
  col = "date",
  start = "2022-01-01",
  end = "2025-12-31",
  p_na = 0.02,
  probs = NULL,
  p_outside = 0,
  p_ambiguous = 0,
  p_tz_shift = 0,
  n_formats = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  n <- nrow(.data)
  nm <- rlang::ensym(col)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  # base date range
  start <- as.Date(start)
  end <- as.Date(end)
  if (end < start) {
    stop("`end` must be >= `start`.")
  }
  base_dates <- start +
    sample.int(as.integer(end - start + 1L), n, replace = TRUE) -
    1L

  # formats + probs
  fmts <- c(
    "iso",
    "ymd_slash",
    "dmy_slash",
    "mdy_slash",
    "dmy_dot",
    "mon_d_yyyy",
    "d_mon_yyyy",
    "iso_datetime"
  )
  p <- rep(1 / length(fmts), length(fmts))
  names(p) <- fmts
  if (!is.null(probs)) {
    if (!all(names(probs) %in% fmts)) {
      stop("Unknown names in `probs`. Allowed: ", paste(fmts, collapse = ", "))
    }
    p[names(probs)] <- probs
    if (any(p < 0)) {
      stop("`probs` cannot be negative.")
    }
    p <- p / sum(p)
  }

  # helper: random time
  rand_time <- function(m) {
    hh <- sprintf("%02d", sample(0:23, m, TRUE))
    mm <- sprintf("%02d", sample(0:59, m, TRUE))
    ss <- sprintf("%02d", sample(0:59, m, TRUE))
    paste0(hh, ":", mm, ":", ss)
  }

  if (!is.null(n_formats)) {
    avail <- fmts[p > 0]
    if (n_formats < 1 || n_formats > length(avail)) {
      stop("`n_formats` must be between 1 and ", length(avail), ".")
    }
    keep <- sample(avail, n_formats)
    p[!fmts %in% keep] <- 0
    p <- p / sum(p)
  }
  fmt_pick <- sample(fmts, n, replace = TRUE, prob = p)
  out <- character(n)

  for (i in seq_len(n)) {
    d <- base_dates[i]
    f <- fmt_pick[i]
    out[i] <- switch(
      f,
      iso = format(d, "%Y-%m-%d"),
      ymd_slash = format(d, "%Y/%m/%d"),
      dmy_slash = format(d, "%d/%m/%Y"),
      mdy_slash = format(d, "%m/%d/%Y"),
      dmy_dot = format(d, "%d.%m.%Y"),
      mon_d_yyyy = format(d, "%b %e, %Y"),
      d_mon_yyyy = format(d, "%d %b %Y"),
      iso_datetime = paste0(
        format(d, "%Y-%m-%d"),
        "T",
        rand_time(1),
        sample(c("Z", "+01:00", "+02:00", "-05:00"), 1)
      )
    )
  }

  # inject empties
  if (p_na > 0) {
    k <- max(0, round(p_na * n))
    if (k > 0) out[sample.int(n, k)] <- ""
  }
  true_dates <- base_dates

  # draw the extra dirt after the original steps, so existing seeds give the
  # same data when these options are off
  pick_rows <- function(prop, exclude) {
    pool <- setdiff(which(out != ""), exclude)
    k <- min(length(pool), round(prop * n))
    if (k <= 0) return(integer(0))
    pool[sample.int(length(pool), k)]
  }
  for (pp in list(p_outside, p_ambiguous, p_tz_shift)) {
    if (!is.numeric(pp) || length(pp) != 1L || pp < 0 || pp > 1) {
      stop("`p_outside`, `p_ambiguous` and `p_tz_shift` must be in [0, 1].")
    }
  }
  used <- integer(0)

  # (1) dates outside the data-collection window, same format as before
  idx <- pick_rows(p_outside, used)
  for (i in idx) {
    shift <- sample.int(365, 1)
    d <- if (runif(1) < 0.5) start - shift else end + shift
    true_dates[i] <- d
    out[i] <- .format_messy_date(d, fmt_pick[i], rand_time)
  }
  used <- c(used, idx)

  # (2) ambiguous day/month order
  idx <- pick_rows(p_ambiguous, used)
  for (i in idx) {
    d <- true_dates[i]
    m <- as.integer(format(d, "%m"))
    day <- sample(setdiff(1:12, m), 1)
    d <- as.Date(sprintf("%s-%02d-%02d", format(d, "%Y"), m, day))
    true_dates[i] <- d
    f <- sample(c("dmy_slash", "mdy_slash"), 1)
    fmt_pick[i] <- f
    out[i] <- .format_messy_date(d, f, rand_time)
  }
  used <- c(used, idx)

  # (3) date-times near midnight whose UTC date differs
  idx <- pick_rows(p_tz_shift, used)
  for (i in idx) {
    d <- true_dates[i]
    if (runif(1) < 0.5) {
      # late evening west of UTC: next day in UTC
      tm <- sprintf("%02d:%02d:%02d", sample(22:23, 1), sample(0:59, 1), sample(0:59, 1))
      off <- sample(c("-03:00", "-05:00", "-08:00"), 1)
    } else {
      # just after midnight east of UTC: previous day in UTC
      tm <- sprintf("%02d:%02d:%02d", sample(0:1, 1), sample(0:59, 1), sample(0:59, 1))
      off <- sample(c("+02:00", "+05:30", "+09:00"), 1)
    }
    out[i] <- paste0(format(d, "%Y-%m-%d"), "T", tm, off)
  }

  true_dates[out == ""] <- NA
  res <- dplyr::mutate(.data, !!nm := out)
  attr(res, "true_dates") <- true_dates
  attr(res, "date_formats") <- fmts[p > 0]
  res
}

# Format one date in one of the messy formats used by dirt_dates()
.format_messy_date <- function(d, f, rand_time) {
  switch(
    f,
    iso = format(d, "%Y-%m-%d"),
    ymd_slash = format(d, "%Y/%m/%d"),
    dmy_slash = format(d, "%d/%m/%Y"),
    mdy_slash = format(d, "%m/%d/%Y"),
    dmy_dot = format(d, "%d.%m.%Y"),
    mon_d_yyyy = format(d, "%b %e, %Y"),
    d_mon_yyyy = format(d, "%d %b %Y"),
    iso_datetime = paste0(
      format(d, "%Y-%m-%d"),
      "T",
      rand_time(1),
      sample(c("Z", "+01:00", "+02:00", "-05:00"), 1)
    )
  )
}
