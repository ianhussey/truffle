#' Apply a Preset Mix of Dirt
#'
#' Applies a sensible chain of `dirt_` functions, in a safe order, at one of
#' three levels of difficulty. Each level adds to the one before:
#' \describe{
#'   \item{`"easy"`}{messy demographics, impossible values, messy missing
#'     codes, exact duplicates, and subtly ruined column names.}
#'   \item{`"medium"`}{plus a completion time with mixed formats, mixed
#'     date formats, inconsistent condition labels, near-duplicates,
#'     careless responders with attention and manipulation checks, and
#'     dirt drawn at random per dataset (gender coding, typos, missing
#'     codes, date formats).}
#'   \item{`"hard"`}{plus missing data not at random, ambiguous and
#'     out-of-window dates, partial duplicates, researcher test rows,
#'     condition and gender merged into one column, and Likert responses as
#'     text labels.}
#' }
#' Item columns are taken from the answer key, so custom scale names work.
#'
#' Trial-level reaction-time data from [truffle_rt_trials()] get dirt that
#' suits them instead: impossible reaction times and missing-value codes,
#' exact duplicated trials, and messy column names (`"easy"`); plus reaction
#' times as text with units (some in seconds), accuracy coded as words for
#' some participants, inconsistent condition labels and near-duplicated
#' trials (`"medium"`); plus a pilot participant left in the data and
#' reaction times recorded in seconds for a whole participant (`"hard"`).
#' Error trials and implausibly fast or slow trials are left as they are:
#' excluding them is part of the analysis, not the cleaning.
#' File-level dirt (header rows, survey-platform exports, encodings) is
#' added when writing, e.g. by [truffle_exercise()] or [write_dirty()].
#'
#' @param .data A data frame from [truffle_likert()] or [truffle_prepost()],
#'   usually with [truffle_demographics()] added, or from
#'   [truffle_rt_trials()].
#' @param difficulty One of `"easy"`, `"medium"` or `"hard"`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return The dirty data frame. Its attribute `"dirt_preset"` holds the
#'   difficulty, and [dirt_log()] returns the records of each step. The
#'   attribute `"solution"` holds the ideally cleaned data to compare a
#'   student's work with (see [truffle_grade()]): the clean values,
#'   without careless responders and participants who failed a check
#'   (their ids are in its attribute `"excluded_ids"`), with values that
#'   cannot be recovered (impossible values, missing-value codes) as `NA`,
#'   and without the check columns.
#' @examples
#' dat <- truffle_likert(n_per_condition = 30, n_items = 5, seed = 1) |>
#'   truffle_demographics()
#' messy <- dirt_preset(dat, "medium", seed = 1)
#' head(messy)
#' names(dirt_log(messy))
#' @export
dirt_preset <- function(.data, difficulty = c("easy", "medium", "hard"),
                        seed = NULL) {
  stopifnot(is.data.frame(.data))
  difficulty <- match.arg(difficulty)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  lvl <- match(difficulty, c("easy", "medium", "hard"))
  key <- attr(.data, "truffle_key", exact = TRUE)
  if (identical(key$design, "rt_trials")) {
    return(.dirt_preset_rt(.data, difficulty, lvl, key))
  }
  items <- if (!is.null(key)) key$items$item else grep("^X", names(.data), value = TRUE)
  n_levels <- if (!is.null(key)) {
    stats::setNames(key$targets$n_levels[match(key$items$scale, key$targets$scale)],
                    key$items$item)
  } else {
    NULL
  }
  has_cond <- "condition" %in% names(.data)
  has_demo <- all(c("age", "gender") %in% names(.data))
  logs <- list()
  keep_log <- function(d) {
    for (nm in names(dirt_log(d))) logs[[nm]] <<- attr(d, nm, exact = TRUE)
    d
  }

  d <- .data
  exclude <- rep(FALSE, nrow(d))
  if (lvl >= 2) {
    d$completion_time <- round(
      truffle_reaction_times(nrow(d), meanlog = 6, sdlog = .5) * 1000
    )
    d$date <- NA
    d <- keep_log(dirt_dates(d, col = "date", n_formats = 3,
                             p_outside = if (lvl >= 3) .03 else 0,
                             p_ambiguous = if (lvl >= 3) .1 else 0))
  }
  if (lvl >= 2) {
    d <- keep_log(dirt_careless(d, prop = .06, cols = items,
                                time_col = "completion_time"))
    d <- keep_log(dirt_checks(d, cols = items, manipulation = has_cond))
    exclude[attr(d, "careless", exact = TRUE)$row] <- TRUE
    exclude <- exclude | attr(d, "checks", exact = TRUE)$failed
  }
  # the clean version of everything added so far, for the solution
  base <- d
  before <- d[items]
  if (has_demo) {
    d <- keep_log(dirt_demographics(
      d,
      gender_coding = if (lvl >= 2) "random" else "words",
      typos = if (lvl >= 2) "generated" else "fixed"
    ))
  }
  d <- keep_log(dirt_impossible_values(
    d, prop = .02, cols = items, n_levels = n_levels,
    replacement_value = if (lvl >= 2) "random" else 99
  ))
  na_cells <- .changed_cells(before, d[items], d$id)
  if (lvl >= 3) {
    d <- keep_log(dirt_value_labels(d, cols = items, p_inconsistent = .03))
  }
  before <- d[items]
  d <- keep_log(dirt_missingness(
    d, prop = .03, cols = items,
    pool = if (lvl >= 2) "random" else c(NA, "NA", -99, -999, "", "missing"),
    mechanism = if (lvl >= 3) "MNAR" else "MCAR"
  ))
  na_cells <- rbind(na_cells, .changed_cells(before, d[items], d$id))
  if (lvl >= 2) {
    d <- keep_log(dirt_numbers(d, cols = "completion_time", p_mixed = .1,
                               p_approx = .03))
  }
  if (lvl >= 2 && has_cond) {
    d <- keep_log(dirt_categories(d, cols = "condition", prop = .08))
  }
  if (lvl >= 3 && has_cond && has_demo) {
    d <- keep_log(dirt_untidy(d, cols = c("condition", "gender"), sep = "_"))
  }
  d <- keep_log(dirt_duplicates(
    d, prop = .03,
    prop_near = if (lvl >= 2) .02 else 0,
    prop_partial = if (lvl >= 3) .02 else 0
  ))
  if (lvl >= 3) {
    d <- keep_log(dirt_test_rows(d, n = 2,
                                 time_col = NULL, date_col = NULL))
  }
  d <- dirt_colnames(d, prop = if (lvl >= 3) .3 else .2,
                     allow_duplicates = FALSE, reserved_prob = 0)
  for (nm in names(logs)) {
    if (is.null(attr(d, nm, exact = TRUE))) attr(d, nm) <- logs[[nm]]
  }
  attr(d, "dirt_preset") <- difficulty
  attr(d, "solution") <- .preset_solution(.data, base, exclude, na_cells, items)
  d
}

# Cells (id, column) whose values differ between two aligned data frames
.changed_cells <- function(before, after, ids) {
  out <- data.frame(id = ids[0], column = character(0))
  for (cc in names(before)) {
    b <- as.character(before[[cc]])
    a <- as.character(after[[cc]])
    ch <- which(is.na(a) != is.na(b) | (!is.na(a) & !is.na(b) & a != b))
    if (length(ch)) out <- rbind(out, data.frame(id = ids[ch], column = cc))
  }
  out
}

# The ideally cleaned data: the clean values, excluded participants removed,
# and unrecoverable values (impossible values, missing codes) as NA
.preset_solution <- function(.data, base, exclude, na_cells, items) {
  sol <- as.data.frame(base)
  sol <- sol[setdiff(names(sol), c(grep("^attention_check_", names(sol), value = TRUE),
                                   "manipulation_check"))]
  if ("date" %in% names(sol)) {
    sol$date <- attr(base, "true_dates", exact = TRUE)
  }
  for (i in seq_len(nrow(na_cells))) {
    sol[[na_cells$column[i]]][sol$id == na_cells$id[i]] <- NA
  }
  sol <- sol[!exclude, , drop = FALSE]
  rownames(sol) <- NULL
  key <- attr(.data, "truffle_key", exact = TRUE)
  if (!is.null(key)) {
    attr(sol, "truffle_key") <- key
  }
  attr(sol, "excluded_ids") <- base$id[exclude]
  sol
}

# dirt_preset() for trial-level reaction times
.dirt_preset_rt <- function(.data, difficulty, lvl, key) {
  d <- as.data.frame(.data)
  n <- nrow(d)
  rt <- d$rt
  rt_txt <- if (lvl >= 2) {
    dirt_numbers(d["rt"], cols = "rt", p_mixed = .05)$rt
  } else {
    rt
  }
  # a whole participant recorded in seconds
  if (lvl >= 3) {
    p_sec <- sample(unique(d$id), 1)
    in_sec <- d$id == p_sec
    rt_txt[in_sec] <- format(rt[in_sec] / 1000, nsmall = 3, trim = TRUE)
  }
  # impossible reaction times and missing-value codes: unrecoverable
  bad <- sort(sample.int(n, max(1, round(.02 * n))))
  codes <- if (lvl >= 2) {
    sample(c("-99", "-999", "", "NA", "missing", "timeout", "0", "-1"),
           sample(2:4, 1))
  } else {
    c(NA, "-99", "0")
  }
  rt_txt <- as.character(rt_txt)
  rt_txt[bad] <- sample(codes, length(bad), replace = TRUE)
  d$rt <- if (lvl >= 2) rt_txt else suppressWarnings(as.numeric(rt_txt))
  # accuracy coded as words for some participants (another script version)
  if (lvl >= 2) {
    ids <- unique(d$id)
    wordy <- d$id %in% sample(ids, max(1, round(length(ids) / 4)))
    d$correct <- as.character(d$correct)
    d$correct[wordy] <- ifelse(d$correct[wordy] == "1", "correct", "error")
    d <- dirt_categories(d, cols = "condition", prop = .05)
  }
  base_n <- nrow(d)
  # a pilot participant left in the data
  if (lvl >= 3) {
    pilot <- d[d$id == sample(unique(d$id), 1), , drop = FALSE]
    pilot$id <- if (is.numeric(d$id)) 999 else "pilot"
    d <- rbind(pilot, d)
  }
  d <- dirt_duplicates(d, prop = .01, prop_near = if (lvl >= 2) .005 else 0,
                       keep_cols = c("id", "trial", "condition", "correct"))
  dups <- attr(d, "duplicates", exact = TRUE)
  d <- d[order(suppressWarnings(as.numeric(d$id)), d$trial), , drop = FALSE]
  rownames(d) <- NULL
  attr(d, "duplicates") <- dups
  d <- dirt_colnames(d, prop = if (lvl >= 3) .4 else .2,
                     allow_duplicates = FALSE, reserved_prob = 0)
  attr(d, "dirt_preset") <- difficulty

  sol <- as.data.frame(.data)
  sol$rt[bad] <- NA
  rownames(sol) <- NULL
  attr(sol, "truffle_key") <- key
  attr(sol, "excluded_ids") <- if (lvl >= 3) pilot$id[1] else sol$id[0]
  attr(d, "solution") <- sol
  d
}
