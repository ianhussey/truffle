#' Make Category Labels Inconsistent
#'
#' Writes some entries of categorical columns (e.g., `condition`) in
#' inconsistent ways: stray spaces, different case, abbreviations, typos, or
#' synonyms. `table()` then shows more categories than there really are, and
#' students must harmonize them before analysis.
#'
#' @param .data A data frame.
#' @param cols Character vector of columns to modify. Default `"condition"`.
#' @param prop Proportion of entries per column to change. Default 0.1.
#' @param types Kinds of change to sample from: `"space"` (leading or
#'   trailing spaces), `"case"`, `"abbreviation"` (the first 3 to 4
#'   letters, e.g. `"ctrl"`-style), `"typo"` and `"synonym"`.
#' @param synonyms Optional named list of alternative labels for each
#'   value, e.g. `list(control = c("waitlist", "no intervention"))`. Used by
#'   `"synonym"`; values without synonyms get another type of change.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the modified columns as character.
#' @examples
#' dat <- data.frame(condition = rep(c("control", "treatment"), each = 20))
#' messy <- dirt_categories(dat, prop = 0.3,
#'                          synonyms = list(control = "ctrl group"), seed = 1)
#' table(messy$condition)
#' @export
dirt_categories <- function(
  .data,
  cols = "condition",
  prop = 0.1,
  types = c("space", "case", "abbreviation", "typo", "synonym"),
  synonyms = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data), prop >= 0, prop <= 1)
  types <- match.arg(types, several.ok = TRUE)
  bad <- setdiff(cols, names(.data))
  if (length(bad) > 0) {
    stop("Columns not found in `.data`: ", paste(bad, collapse = ", "))
  }
  if (!is.null(seed)) {
    set.seed(seed)
  }
  for (cc in cols) {
    x <- as.character(.data[[cc]])
    ok <- which(!is.na(x) & nchar(x) > 0)
    k <- round(prop * length(ok))
    if (k > 0) {
      idx <- ok[sample.int(length(ok), k)]
      x[idx] <- vapply(x[idx], function(v) {
        .vary_label(v, sample(types, 1), synonyms[[v]])
      }, character(1))
    }
    .data[[cc]] <- x
  }
  .data
}

# One inconsistent version of a label
.vary_label <- function(v, type, syn = NULL) {
  if (type == "synonym" && length(syn) == 0) {
    type <- "case"
  }
  switch(
    type,
    space = sample(c(paste0(v, " "), paste0(" ", v), paste0(v, "  ")), 1),
    case = {
      opts <- unique(c(toupper(v), tools::toTitleCase(v),
                       paste0(toupper(substr(v, 1, 1)), substr(v, 2, nchar(v)))))
      opts <- setdiff(opts, v)
      if (length(opts) == 0) paste0(v, " ") else sample(opts, 1)
    },
    abbreviation = if (nchar(v) > 4) substr(v, 1, sample(3:4, 1)) else toupper(v),
    typo = .typo(v),
    synonym = sample(syn, 1)
  )
}

# One random typing error: swap, drop, double or replace a letter
.typo <- function(v) {
  ch <- strsplit(v, "")[[1]]
  L <- length(ch)
  if (L < 3) {
    return(paste0(v, v))
  }
  i <- sample.int(L - 1, 1)
  op <- sample(c("swap", "drop", "double", "replace"), 1)
  ch <- switch(
    op,
    swap = {
      ch[c(i, i + 1)] <- ch[c(i + 1, i)]
      ch
    },
    drop = ch[-i],
    double = append(ch, ch[i], after = i),
    replace = {
      ch[i] <- sample(setdiff(letters, tolower(ch[i])), 1)
      ch
    }
  )
  out <- paste(ch, collapse = "")
  if (identical(out, v)) paste0(v, ch[L]) else out
}
