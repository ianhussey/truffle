#' Format Numeric Columns as Messy Text
#'
#' Converts numeric columns (e.g., reaction times in milliseconds) to
#' character, with thousands separators and a unit (e.g., `"1,234 ms"`).
#' Optionally, some entries are written differently from the rest, as happens
#' when values are typed by hand:
#' \itemize{
#'   \item \strong{mixed formats} (`p_mixed`): no thousands separator, a space
#'     as separator, a different spelling of the unit, no unit, or, for
#'     milliseconds, the value in seconds (`"1.23 s"`);
#'   \item \strong{approximate values} (`p_approx`): `"approx 1200"`,
#'     `"~1200"`, `"c. 1200"`, `"1200?"`;
#'   \item \strong{ranges} (`p_range`): `"1200-1300"`, `"1200 to 1300"`.
#' }
#' `NA` stays `NA`.
#'
#' @param .data A data frame.
#' @param cols Character vector of numeric columns to format.
#' @param big_mark Thousands separator (default `","`).
#' @param decimal_mark Decimal mark (default `"."`), used for values in
#'   seconds.
#' @param unit Suffix to append (default `" ms"`).
#' @param p_mixed Proportion of entries per column written in a different
#'   format. Default 0.
#' @param p_approx Proportion of entries per column written as approximate
#'   values. Default 0.
#' @param p_range Proportion of entries per column written as a range around
#'   the value. Default 0.
#' @param alt_units Character vector of other spellings of the unit, used for
#'   mixed formats. If `NULL` (default), spellings are chosen for `"ms"` and
#'   `"s"`, and otherwise the unit without its leading space is used.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A data frame with the specified columns converted to character.
#' @examples
#' dat <- data.frame(id = 1:3, rt = c(512, 1234, 23456))
#' dirt_numbers(dat, cols = "rt")
#'
#' # European-style separators and a different unit
#' dirt_numbers(dat, cols = "rt", big_mark = ".", unit = "ms")
#'
#' # Hand-typed values: mixed formats, approximations and ranges
#' dat <- data.frame(id = 1:12, rt = round(stats::rlnorm(12, 7, 0.4)))
#' dirt_numbers(dat, cols = "rt", p_mixed = 0.3, p_approx = 0.1,
#'              p_range = 0.1, seed = 1)
#' @export
#' @importFrom dplyr mutate across all_of
#' @importFrom tidyselect all_of
dirt_numbers <- function(
  .data,
  cols,
  big_mark = ",",
  decimal_mark = ".",
  unit = " ms",
  p_mixed = 0,
  p_approx = 0,
  p_range = 0,
  alt_units = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  for (p in list(p_mixed, p_approx, p_range)) {
    if (!is.numeric(p) || length(p) != 1L || p < 0 || p > 1) {
      stop("`p_mixed`, `p_approx` and `p_range` must be in [0, 1].")
    }
  }
  if (p_mixed + p_approx + p_range > 1) {
    stop("`p_mixed + p_approx + p_range` must not exceed 1.")
  }
  if (!is.null(seed)) {
    set.seed(seed)
  }

  base_unit <- trimws(unit)
  if (is.null(alt_units)) {
    alt_units <- switch(
      base_unit,
      ms = c(" ms", "ms", " msec", " millisec", " milliseconds", " MS"),
      s = c(" s", "s", " sec", " secs", " seconds"),
      c(unit, base_unit)
    )
  }
  # thousands separator for whole numbers
  fmt <- function(x, mark = big_mark) {
    formatC(x, big.mark = mark, decimal.mark = decimal_mark,
            format = "f", digits = 0)
  }

  dirty_column <- function(x) {
    if (!is.numeric(x)) {
      stop("Selected column is not numeric.")
    }
    n <- length(x)
    out <- paste0(fmt(x), unit)

    ok <- which(!is.na(x))
    k_mixed <- round(p_mixed * length(ok))
    k_approx <- round(p_approx * length(ok))
    k_range <- round(p_range * length(ok))
    k_all <- k_mixed + k_approx + k_range
    if (k_all > 0) {
      picked <- ok[sample.int(length(ok), k_all)]
      i_mixed <- picked[seq_len(k_mixed)]
      i_approx <- picked[k_mixed + seq_len(k_approx)]
      i_range <- picked[k_mixed + k_approx + seq_len(k_range)]

      styles <- c("no_mark", "space_mark", "alt_unit", "no_unit")
      if (base_unit == "ms") styles <- c(styles, "seconds")
      for (i in i_mixed) {
        out[i] <- switch(
          sample(styles, 1),
          no_mark = paste0(fmt(x[i], ""), unit),
          space_mark = paste0(fmt(x[i], " "), unit),
          alt_unit = paste0(fmt(x[i]), sample(alt_units, 1)),
          no_unit = fmt(x[i]),
          seconds = paste0(
            formatC(x[i] / 1000, format = "f", digits = 2,
                    decimal.mark = decimal_mark),
            sample(c(" s", "s", " sec"), 1)
          )
        )
      }
      for (i in i_approx) {
        v <- fmt(signif(x[i], 2), "")
        out[i] <- sprintf(sample(c("approx %s", "~%s", "c. %s", "%s?",
                                   "about %s"), 1), v)
        if (runif(1) < 0.5) out[i] <- paste0(out[i], unit)
      }
      for (i in i_range) {
        w <- max(1, signif(abs(x[i]) * 0.1, 1))
        lo <- floor(x[i] / w) * w
        out[i] <- paste0(fmt(lo, ""), sample(c("-", " - ", " to "), 1),
                         fmt(lo + w, ""), unit)
      }
    }
    out[is.na(x)] <- NA_character_
    out
  }

  dplyr::mutate(
    .data,
    dplyr::across(.cols = tidyselect::all_of(cols), .fns = dirty_column)
  )
}
