#' Ruin Column Names
#'
#' Intentionally degrade column names so they have to be repaired in
#' exercises. Three styles are available:
#' \itemize{
#'   \item \strong{subtle} (default): a proportion of names get small
#'     corruptions while staying mostly recognizable: partial case changes,
#'     inserted spaces/dots, added or dropped characters, prefixes/suffixes,
#'     occasional duplicates or reserved names.
#'   \item \strong{platform}: names like a survey-platform export, where
#'     items become numbered questions (`X1_item3` becomes `Q1_3`) and other
#'     columns get the next question numbers. Students need a codebook, or
#'     the `name_map`, to know what each column holds.
#'   \item \strong{question}: the full question text as the name, e.g.
#'     `"X1 item 3. How much do you agree with this statement?"` or
#'     `"What is your age?"`.
#' }
#' The `platform` and `question` styles rename every column except those in
#' `keep`, and ignore `prop`, `allow_duplicates` and `reserved_prob`. Styles
#' can be combined by calling the function twice, e.g. `question` then
#' `subtle`.
#'
#' @param .data A data.frame or tibble.
#' @param prop Proportion of column names to corrupt (0 to 1), for the `subtle`
#'   style. Default 0.25.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#' @param allow_duplicates If TRUE, may introduce duplicate names (default TRUE).
#' @param reserved_prob Small probability to replace a ruined name with a
#'   reserved/awkward name like "TRUE" or "0 invalid". Default 0.03.
#' @param style One of `"subtle"` (default), `"platform"` or `"question"`.
#' @param keep Character vector of columns that the `platform` and `question`
#'   styles leave unchanged. Default `"id"`.
#' @param labels Optional named character vector of question texts for the
#'   `question` style, named by column (e.g., `c(age = "How old are you?")`).
#'   Columns without a label get a generated one.
#'
#' @return The same data with corrupted column names. Adds attribute
#'   \code{"name_map"} containing a data.frame with \code{old} and \code{new}.
#' @export
#'
#' @examples
#' set.seed(1)
#' dat <- data.frame(
#'   id = 1:3,
#'   extroversion_sum_score = c(12, 15, 14),
#'   agreeableness_sum_score = c(10, 9, 13),
#'   reaction_time_ms = c(350, 420, 390)
#' )
#' bad <- dirt_colnames(dat, prop = 0.6, seed = 123)
#' attr(bad, "name_map")
#'
#' items <- data.frame(id = 1:2, age = c(23, 41), X1_item1 = 1:2,
#'                     X1_item2 = 3:4, X2_item1 = 5:6)
#' names(dirt_colnames(items, style = "platform"))
#' names(dirt_colnames(items, style = "question"))
dirt_colnames <- function(
  .data,
  prop = 0.25,
  allow_duplicates = TRUE,
  reserved_prob = 0.03,
  style = c("subtle", "platform", "question"),
  keep = "id",
  labels = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  style <- match.arg(style)
  if (!is.null(seed)) {
    set.seed(seed)
  }

  nms <- names(.data)
  if (style != "subtle") {
    new <- if (style == "platform") {
      .platform_names(nms, keep)
    } else {
      .question_names(nms, keep, labels)
    }
    names(.data) <- new
    attr(.data, "name_map") <- data.frame(old = nms, new = new,
                                          stringsAsFactors = FALSE)
    return(.data)
  }

  n <- length(nms)
  k <- max(0, min(n, round(prop * n)))
  if (k == 0) {
    return(.data)
  }

  pick <- sample(seq_len(n), k, replace = FALSE)

  # helpers (base R; small, partial corruptions)
  cap1 <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  to_camel_partial <- function(s) {
    parts <- unlist(strsplit(s, "[^A-Za-z0-9]+"))
    if (length(parts) <= 1) {
      return(cap1(s))
    }
    paste0(tolower(parts[1]), paste0(cap1(parts[-1]), collapse = ""))
  }
  swap_sep <- function(s) {
    # replace some underscores with spaces or dots (not all)
    s <- sub("_", " ", s) # first occurrence to space
    s <- sub("_", ".", s) # next occurrence to dot
    s
  }
  insert_space <- function(s) {
    if (nchar(s) < 3) {
      return(paste0(s, " "))
    }
    pos <- sample(2:(nchar(s) - 1), 1)
    paste0(substr(s, 1, pos), " ", substr(s, pos + 1, nchar(s)))
  }
  drop_chars <- function(s) {
    L <- nchar(s)
    if (L <= 4) {
      return(s)
    }
    m <- sample(1:2, 1)
    idx <- sort(sample(2:(L - 1), m)) # avoid first char to keep recognizability
    paste0(strsplit(s, "")[[1]][-idx], collapse = "")
  }
  add_noise <- function(s) {
    pool_pre <- c("", "", "", " ", "0 ", "~", "#")
    pool_suf <- c("", "", "", " *", " (1)", " v2", "_old")
    paste0(sample(pool_pre, 1), s, sample(pool_suf, 1))
  }
  tweak_case <- function(s) {
    # apply a case style but not fully: maybe title first token only, or camelize base
    if (grepl("_", s)) {
      return(to_camel_partial(s))
    }
    # otherwise randomly title-case a prefix
    parts <- strsplit(s, " ")[[1]]
    if (length(parts) > 1) {
      parts[1] <- cap1(tolower(parts[1]))
      return(paste(parts, collapse = " "))
    }
    cap1(tolower(s))
  }
  make_reserved <- function() {
    sample(c("TRUE", "FALSE", "NULL", "NA", "Inf", "0 invalid"), 1)
  }

  new <- nms
  for (i in pick) {
    s <- nms[i]
    # apply 2–3 random subtle operations
    ops <- sample(c("sep", "space", "drop", "noise", "case"), sample(2:3, 1))
    for (op in ops) {
      s <- switch(
        op,
        sep = swap_sep(s),
        space = insert_space(s),
        drop = drop_chars(s),
        noise = add_noise(s),
        case = tweak_case(s),
        s
      )
    }
    # occasionally force a reserved/bad name
    if (runif(1) < reserved_prob) {
      s <- make_reserved()
    }

    new[i] <- s
  }

  # optionally create duplicates by copying some new names
  if (allow_duplicates && n >= 2 && runif(1) < 0.25) {
    m <- max(1, round(0.1 * n))
    dup_from <- sample(seq_len(n), m, replace = TRUE)
    dup_to <- sample(seq_len(n), m, replace = FALSE)
    new[dup_to] <- new[dup_from]
  }

  # assign and attach map
  names(.data) <- new
  attr(.data, "name_map") <- data.frame(
    old = nms,
    new = new,
    stringsAsFactors = FALSE
  )
  return(.data)
}

# Split item names like "X1_item3" or "BDI_item_12" into scale and item number
.split_item_names <- function(nms) {
  rx <- "^(.+?)_?item_?(\\d+)$"
  is_item <- grepl(rx, nms, perl = TRUE)
  data.frame(
    is_item = is_item,
    scale = ifelse(is_item, sub(rx, "\\1", nms, perl = TRUE), NA_character_),
    item = ifelse(is_item, sub(rx, "\\2", nms, perl = TRUE), NA_character_),
    stringsAsFactors = FALSE
  )
}

# Survey-platform style names: Q1_1, Q1_2, ..., Q4, Q5
.platform_names <- function(nms, keep) {
  parts <- .split_item_names(nms)
  new <- nms
  q <- 0L
  scale_q <- list()
  for (i in seq_along(nms)) {
    if (nms[i] %in% keep) next
    if (parts$is_item[i]) {
      sc <- parts$scale[i]
      if (is.null(scale_q[[sc]])) {
        q <- q + 1L
        scale_q[[sc]] <- q
      }
      new[i] <- paste0("Q", scale_q[[sc]], "_", as.integer(parts$item[i]))
    } else {
      q <- q + 1L
      new[i] <- paste0("Q", q)
    }
  }
  new
}

# Full question text as names
.question_names <- function(nms, keep, labels) {
  known <- c(
    age = "What is your age?",
    gender = "What is your gender?",
    condition = "Condition (assigned by the survey)",
    date = "Date of participation",
    completion_time = "Time taken to complete the survey",
    block_trial = "Block and trial",
    id = "Participant ID"
  )
  parts <- .split_item_names(nms)
  new <- nms
  for (i in seq_along(nms)) {
    if (nms[i] %in% keep) next
    if (!is.null(labels) && nms[i] %in% names(labels)) {
      new[i] <- labels[[nms[i]]]
    } else if (parts$is_item[i]) {
      new[i] <- paste0(
        parts$scale[i], " item ", as.integer(parts$item[i]),
        ". How much do you agree with this statement?"
      )
    } else if (nms[i] %in% names(known)) {
      new[i] <- known[[nms[i]]]
    } else {
      words <- gsub("[_.]+", " ", nms[i])
      new[i] <- paste0(toupper(substr(words, 1, 1)), substr(words, 2, nchar(words)))
    }
  }
  new
}
