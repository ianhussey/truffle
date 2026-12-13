#' Add Messy Demographics Columns
#'
#' Makes the `age` and `gender` columns of a data frame messy, for teaching
#' data cleaning. If `.data` already has `age` and `gender` columns (e.g., from
#' [truffle_demographics()]), those values are dirtied in place, so the clean
#' values are known and the cleaned result can be checked against them. If
#' either column is missing, it is first generated (ages 18 to 45, genders
#' drawn from `gender_probs`) and then dirtied.
#'
#' Messy entries include:
#' \itemize{
#'   \item ages spelled out as words (`"twenty one"`) or replaced by a gender
#'     label (`p_messy_age`);
#'   \item plausible data-entry errors in age: a dropped or repeated digit
#'     (`"2"`, `"222"`) or digits typed in the wrong order (`"42"` for 24)
#'     (`p_age_typo`);
#'   \item a birth year typed instead of an age (`p_birth_year`);
#'   \item an age typed into the gender column (`p_age_in_gender`);
#'   \item case variants, misspellings and synonyms of genders
#'     (`p_fmt_misspell`).
#' }
#'
#' @param .data A data frame.
#' @param p_messy_age Numeric in \eqn{[0,1]}. Probability that an `age` entry
#'   is spelled out in words or replaced with a gender label. Default 0.05.
#' @param gender_probs A named numeric vector of probabilities for the gender
#'   categories, used only when `.data` has no `gender` column. Default
#'   `c(male = .29, female = .68, nonbinary = .03)`.
#' @param p_age_in_gender Numeric in \eqn{[0,1]}. Probability that a `gender`
#'   entry is replaced by a numeric age. Default 0.05.
#' @param p_fmt_misspell Numeric in \eqn{[0,1]}. Probability that an otherwise
#'   correct gender gets a case change, misspelling or synonym. Default 0.10.
#' @param p_age_typo Numeric in \eqn{[0,1]}. Probability that an age has a
#'   digit dropped, repeated or swapped. Default 0.02.
#' @param p_birth_year Numeric in \eqn{[0,1]}. Probability that an age is
#'   replaced by the matching birth year. Default 0.02.
#' @param year Integer. The year of data collection, used to compute birth
#'   years. Default 2025.
#' @param gender_coding How genders are written: `"words"` (default:
#'   `male`, `female`, `nonbinary`), `"letters"` (`M`, `F`, `X`),
#'   `"numbers"` (`1`, `2`, `3`), `"german"` (`männlich`, `weiblich`,
#'   `divers`), or `"random"` to pick one of these per dataset, so a recode
#'   written for one dataset does not fit the next.
#' @param typos How misspellings are made: `"fixed"` (default) samples from a
#'   short fixed list per gender, which is the same in every dataset;
#'   `"generated"` creates new ones by random letter swaps, drops,
#'   doublings, replacements, case and spacing changes, so each dataset has
#'   different variants. Codings other than `"words"` always use
#'   `"generated"`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with character columns `age` and `gender`. The attribute
#'   `"demographics"` records the gender coding used. If `.data` has
#'   an `id` column, the columns are ordered `id`, `age`, `gender`, then the
#'   rest; otherwise `age` and `gender` come first.
#'
#' @examples
#' # Dirty existing, known demographics
#' clean <- truffle_demographics(data.frame(id = 1:20))
#' messy <- dirt_demographics(clean, p_age_typo = 0.2, p_birth_year = 0.2, seed = 1)
#' cbind(clean[c("age", "gender")], messy[c("age", "gender")])
#'
#' # Generate and dirty in one step
#' dirt_demographics(data.frame(id = 1:5), seed = 123)
#' @export
#' @importFrom dplyr mutate relocate
#' @importFrom stats runif
dirt_demographics <- function(
  .data,
  p_messy_age = 0.05,
  gender_probs = c(male = .29, female = .68, nonbinary = .03),
  p_age_in_gender = 0.05,
  p_fmt_misspell = 0.10,
  p_age_typo = 0.02,
  p_birth_year = 0.02,
  year = 2025L,
  gender_coding = c("words", "letters", "numbers", "german", "random"),
  typos = c("fixed", "generated"),
  seed = NULL
) {
  gender_coding <- match.arg(gender_coding)
  typos <- match.arg(typos)
  stopifnot(is.data.frame(.data))
  for (p in list(p_messy_age, p_age_in_gender, p_fmt_misspell, p_age_typo, p_birth_year)) {
    if (!is.numeric(p) || length(p) != 1L || p < 0 || p > 1) {
      stop("Probabilities must be single numbers in [0, 1].")
    }
  }
  if (!is.null(seed)) {
    set.seed(seed)
  }
  n <- nrow(.data)

  # ----- clean values: existing columns, else generated -----
  if ("age" %in% names(.data)) {
    age_num <- suppressWarnings(as.integer(.data$age))
  } else {
    age_num <- sample(18:45, n, replace = TRUE)
  }
  if ("gender" %in% names(.data)) {
    gender_clean <- as.character(.data$gender)
  } else {
    gender_chr_names <- names(gender_probs)
    if (is.null(gender_chr_names) || any(gender_chr_names == "")) {
      stop("`gender_probs` must be a named numeric vector.")
    }
    gender_clean <- sample(
      gender_chr_names,
      size = n,
      replace = TRUE,
      prob = as.numeric(gender_probs)
    )
  }

  # ----- age -----
  age_chr <- as.character(age_num)
  ok_age <- !is.na(age_num)

  # (A) spelled out in words, or a gender label
  is_messy_age <- ok_age & runif(n) < p_messy_age
  if (any(is_messy_age)) {
    age_chr[is_messy_age] <- vapply(
      age_num[is_messy_age],
      function(a) {
        if (runif(1) < 0.15) sample(c("male", "female"), 1) else .number_to_words(a)
      },
      character(1)
    )
  }

  # (B) typo: dropped, repeated or swapped digit
  is_typo <- ok_age & !is_messy_age & runif(n) < p_age_typo
  if (any(is_typo)) {
    age_chr[is_typo] <- vapply(age_chr[is_typo], .digit_typo, character(1))
  }

  # (C) birth year instead of age
  is_by <- ok_age & !is_messy_age & !is_typo & runif(n) < p_birth_year
  if (any(is_by)) {
    age_chr[is_by] <- as.character(
      as.integer(year) - age_num[is_by] - sample(0:1, sum(is_by), replace = TRUE)
    )
  }

  # ----- gender -----
  if (gender_coding == "random") {
    gender_coding <- sample(c("words", "letters", "numbers", "german"), 1)
  }
  codes <- .gender_codes(gender_coding, unique(stats::na.omit(gender_clean)))
  gender_chr <- unname(ifelse(is.na(gender_clean), NA_character_,
                              codes[gender_clean]))
  if (gender_coding != "words") {
    typos <- "generated"
  }

  # (A) a numeric age typed into gender
  idx_age_in_gender <- runif(n) < p_age_in_gender
  gender_chr[idx_age_in_gender] <- as.character(sample(
    18:45,
    sum(idx_age_in_gender),
    replace = TRUE
  ))

  # (B) among the rest: case variants, misspellings, synonyms
  idx_tweak <- !idx_age_in_gender & !is.na(gender_clean) &
    runif(n) < p_fmt_misspell
  if (any(idx_tweak)) {
    tweak <- if (typos == "fixed") {
      .tweak_gender
    } else {
      function(g) .vary_label(g, sample(c("space", "case", "typo"), 1))
    }
    gender_chr[idx_tweak] <- vapply(gender_chr[idx_tweak], tweak, character(1))
  }

  # ----- assemble & order -----
  out <- dplyr::mutate(.data, age = age_chr, gender = gender_chr)
  if ("id" %in% names(out)) {
    out <- dplyr::relocate(out, "id", "age", "gender")
  } else {
    out <- dplyr::relocate(out, "age", "gender")
  }
  attr(out, "demographics") <- list(gender_coding = gender_coding,
                                    gender_codes = codes)
  out
}

# Labels for each gender under a coding scheme
.gender_codes <- function(coding, values) {
  known <- switch(
    coding,
    words = c(male = "male", female = "female", nonbinary = "nonbinary"),
    letters = c(male = "M", female = "F", nonbinary = "X"),
    numbers = c(male = "1", female = "2", nonbinary = "3"),
    german = c(male = "m\u00e4nnlich", female = "weiblich", nonbinary = "divers")
  )
  other <- setdiff(values, names(known))
  extra <- if (coding == "numbers") {
    stats::setNames(as.character(length(known) + seq_along(other)), other)
  } else {
    stats::setNames(other, other)
  }
  c(known, extra)
}

# Spell out a whole number from 0 to 99 in English words
.number_to_words <- function(x) {
  ones <- c("zero", "one", "two", "three", "four", "five", "six", "seven",
            "eight", "nine", "ten", "eleven", "twelve", "thirteen", "fourteen",
            "fifteen", "sixteen", "seventeen", "eighteen", "nineteen")
  tens <- c("", "", "twenty", "thirty", "forty", "fifty", "sixty", "seventy",
            "eighty", "ninety")
  if (x < 20) {
    return(ones[x + 1])
  }
  if (x >= 100) {
    return(as.character(x))
  }
  t <- tens[x %/% 10 + 1]
  o <- x %% 10
  if (o == 0) t else paste(t, ones[o + 1])
}

# Introduce one typing error into a string of digits
.digit_typo <- function(s) {
  chars <- strsplit(s, "")[[1]]
  L <- length(chars)
  ops <- c("drop", "repeat")
  if (L >= 2 && chars[1] != chars[2]) {
    ops <- c(ops, "swap")
  }
  op <- sample(ops, 1)
  i <- sample.int(L, 1)
  switch(
    op,
    drop = if (L > 1) paste(chars[-i], collapse = "") else paste0(s, s),
    `repeat` = paste(append(chars, chars[i], after = i), collapse = ""),
    swap = paste(chars[c(2, 1, seq_len(L)[-(1:2)])], collapse = "")
  )
}

# Case variants, misspellings and synonyms of a gender label
.tweak_gender <- function(g) {
  pool <- switch(
    tolower(g),
    male = c("Male", "MALE", "MalE", "mal", "malee", "ma le", "mle", "man", "M"),
    female = c("Female", "FEMALE", "FeMale", "femail", "femlae", "femle",
               "fem ale", "woman", "F"),
    nonbinary = c("nb", "Non-binary", "non binary", "nobinary", "enby"),
    c(toupper(g), paste0(g, " "), sub("^(.)", "\\U\\1", g, perl = TRUE))
  )
  sample(pool, 1)
}
