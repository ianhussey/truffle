#' Grade a Cleaned Dataset Against the Solution
#'
#' Compares a student's cleaned data with the ideally cleaned data (the
#' `solution` of [truffle_exercise()], or the attribute `"solution"` added by
#' [dirt_preset()]) and reports what differs: participants that are missing
#' or should have been excluded, duplicated ids, missing and extra columns,
#' cell values that differ, and how far the main results (from the answer
#' key's scales) are from the correct ones.
#'
#' Columns are matched by name, so rename them to the intended names first
#' (see the exercise's codebook). Rows are matched by `id`, or by `id` and
#' `trial` for trial-level data (one row per trial, as from
#' [truffle_rt_trials()]), where ids are then shown as `"id/trial"`. Values are
#' compared as numbers when the solution column is numeric (so `"4"` matches
#' `4`), as dates when it is a date, and otherwise as text ignoring case and
#' surrounding spaces. A value set to `NA` where the solution has one is
#' counted separately from a wrong value, because it may be a defensible
#' choice.
#'
#' @param submission The student's cleaned data frame.
#' @param solution The ideally cleaned data frame, or a list from
#'   [truffle_exercise()] (its `solution` is used).
#' @param id Name of the participant id column, or several columns that
#'   together identify a row. Default `"id"`, with `"trial"` added when the
#'   solution has several rows per id and a `trial` column.
#' @param tolerance Numeric tolerance for comparing numbers. Default `1e-6`.
#'
#' @return An object of class `"truffle_grade"`: a list with `rows` (counts
#'   and the missing, extra and duplicated ids), `columns` (missing and extra
#'   columns), `cells` (one row per shared column: cells compared, matching,
#'   set to `NA`, filled where the solution has `NA`, and wrong) and
#'   `results` (the solution's and the submission's results per scale, when
#'   the solution has an answer key and the item columns are present; for
#'   reaction-time data, the effect on correct trials between 150 and 2500
#'   ms). Its print method gives a short report.
#' @seealso [truffle_grade_class()] to grade a whole class; [truffle_exercise()],
#'   [dirt_preset()]
#' @examples
#' ex <- truffle_exercise(n_per_condition = 40, difficulty = "easy", seed = 1)
#'
#' # a perfect submission
#' truffle_grade(ex$solution, ex)
#'
#' # a careless one: the dirty data with only the column names fixed
#' attempt <- ex$dirty
#' map <- dirt_log(ex)$name_map
#' names(attempt) <- map$old[match(names(attempt), map$new)]
#' truffle_grade(attempt, ex)
#' @export
truffle_grade <- function(submission, solution, id = "id", tolerance = 1e-6) {
  if (inherits(solution, "truffle_exercise")) {
    solution <- solution$solution
  }
  stopifnot(is.data.frame(submission), is.data.frame(solution))
  if (identical(id, "id") && "trial" %in% names(solution) &&
      anyDuplicated(solution$id)) {
    id <- c("id", "trial")
  }
  if (!all(id %in% names(solution))) {
    stop("The solution has no `", paste(setdiff(id, names(solution)), collapse = "`, `"), "` column.")
  }
  if (!all(id %in% names(submission))) {
    stop("The submission has no `", paste(setdiff(id, names(submission)), collapse = "`, `"),
         "` column to match rows by.")
  }
  row_key <- function(d) {
    do.call(paste, c(lapply(d[id], function(v) trimws(as.character(v))),
                     sep = "/"))
  }
  sub_id <- row_key(submission)
  sol_id <- row_key(solution)

  rows <- list(
    n_solution = length(sol_id),
    n_submission = length(sub_id),
    missing_ids = setdiff(sol_id, sub_id),
    extra_ids = setdiff(unique(sub_id), sol_id),
    duplicated_ids = unique(sub_id[duplicated(sub_id)])
  )
  shared_cols <- intersect(names(solution), names(submission))
  columns <- list(
    missing = setdiff(names(solution), names(submission)),
    extra = setdiff(names(submission), names(solution))
  )

  common <- intersect(sol_id, sub_id)
  i_sol <- match(common, sol_id)
  i_sub <- match(common, sub_id)
  cells <- do.call(rbind, lapply(setdiff(shared_cols, id), function(cc) {
    .compare_column(solution[[cc]][i_sol], submission[[cc]][i_sub], cc,
                    tolerance)
  }))
  if (is.null(cells)) {
    cells <- data.frame(column = character(0), compared = integer(0),
                        match = integer(0), set_na = integer(0),
                        filled_na = integer(0), wrong = integer(0))
  }

  results <- NULL
  key <- attr(solution, "truffle_key", exact = TRUE)
  if (!is.null(key) && !is.null(key$items) &&
      all(key$items$item %in% names(submission))) {
    results <- .grade_results(submission, solution, key)
  } else if (identical(key$design, "rt_trials") &&
             all(c("id", "condition", "rt", "correct") %in% names(submission))) {
    results <- .grade_rt_results(submission, solution)
  }

  structure(list(rows = rows, columns = columns, cells = cells,
                 results = results),
            class = "truffle_grade")
}

# Compare one column of aligned values
.compare_column <- function(truth, sub, column, tolerance) {
  if (is.factor(truth)) truth <- as.character(truth)
  if (is.factor(sub)) sub <- as.character(sub)
  if (inherits(truth, "Date")) {
    truth <- as.numeric(truth)
    sub <- if (inherits(sub, "Date")) {
      as.numeric(sub)
    } else {
      as.numeric(suppressWarnings(as.Date(as.character(sub), optional = TRUE)))
    }
    numeric <- TRUE
  } else if (is.numeric(truth) || is.logical(truth)) {
    truth <- as.numeric(truth)
    sub <- suppressWarnings(as.numeric(as.character(sub)))
    numeric <- TRUE
  } else {
    truth <- tolower(trimws(as.character(truth)))
    sub <- tolower(trimws(as.character(sub)))
    sub[sub == ""] <- NA
    numeric <- FALSE
  }
  both <- !is.na(truth) & !is.na(sub)
  same <- if (numeric) {
    abs(truth[both] - sub[both]) <= tolerance
  } else {
    truth[both] == sub[both]
  }
  data.frame(
    column = column,
    compared = length(truth),
    match = sum(same) + sum(is.na(truth) & is.na(sub)),
    set_na = sum(!is.na(truth) & is.na(sub)),
    filled_na = sum(is.na(truth) & !is.na(sub)),
    wrong = sum(!same)
  )
}

# Main results of the solution and the submission side by side
.grade_results <- function(submission, solution, key) {
  n_levels <- stats::setNames(as.list(key$targets$n_levels), key$targets$scale)
  if (identical(key$design, "prepost")) {
    lv <- if (length(key$n) > 1L) names(key$n) else NULL
    if (!is.null(lv) && !"condition" %in% names(submission)) {
      return(NULL)
    }
    nl <- unlist(n_levels)
    sol <- .prepost_results(solution, key$items, nl, lv, key$times)$results
    sub <- .prepost_results(submission, key$items, nl, lv, key$times)$results
    return(.results_side_by_side(sol, sub, c("n", "mean_change", "d_z", "d",
                                             "t", "p", "F", "eta_sq",
                                             "alpha_pre", "alpha_post")))
  }
  between <- !identical(key$design, "crosssectional") &&
    "condition" %in% names(solution)
  lv <- if (between) names(key$n) else NULL
  cond <- if (between && "condition" %in% names(submission)) "condition" else NULL
  sol_all <- .truffle_results(solution, key$items, n_levels,
                              if (between) "condition" else NULL, lv)
  sub_all <- .truffle_results(submission, key$items, n_levels, cond,
                              if (is.null(cond)) NULL else lv)
  sol <- sol_all$results
  sub <- sub_all$results
  # correlations between scales, as r_<other scale>
  r_cols <- character(0)
  if (!between && nrow(sol) > 1L) {
    for (sc in sol$scale) {
      nm <- paste0("r_", sc)
      sol[[nm]] <- sol_all$r[sol$scale, sc]
      sub[[nm]] <- sub_all$r[sub$scale, sc]
      sol[[nm]][sol$scale == sc] <- NA
      sub[[nm]][sub$scale == sc] <- NA
      r_cols <- c(r_cols, nm)
    }
  }
  out <- .results_side_by_side(sol, sub, c("n", "d", "t", "p", "F", "eta_sq",
                                           "mean", "sd", "alpha", r_cols))
  out[!is.na(out$solution), , drop = FALSE]
}

# Reaction-time results: the effect on correct trials between 150 and 2500 ms
.grade_rt_results <- function(submission, solution) {
  key <- attr(solution, "truffle_key", exact = TRUE)
  conds <- sub("^mean_", "", grep("^mean_", names(key$results), value = TRUE))
  eff <- function(d) {
    d <- data.frame(id = as.character(d$id),
                    condition = tolower(trimws(as.character(d$condition))),
                    rt = suppressWarnings(as.numeric(as.character(d$rt))),
                    correct = suppressWarnings(as.numeric(as.character(d$correct))))
    keep <- !is.na(d$rt) & d$correct %in% 1 & d$rt >= 150 & d$rt <= 2500
    out <- .rt_effect(d[keep, , drop = FALSE], conds, "rt")
    names(out)[names(out) == "pipeline"] <- "scale"
    out
  }
  .results_side_by_side(eff(solution), eff(submission),
                        c("n_participants", "effect_ms", "d_z", "t", "p"))
}

.results_side_by_side <- function(sol, sub, stats_cols) {
  stats_cols <- intersect(stats_cols, intersect(names(sol), names(sub)))
  out <- do.call(rbind, lapply(stats_cols, function(st) {
    data.frame(scale = sol$scale, statistic = st, solution = sol[[st]],
               submission = sub[[st]][match(sol$scale, sub$scale)])
  }))
  out$difference <- out$submission - out$solution
  out[order(match(out$scale, sol$scale)), , drop = FALSE]
}

#' @export
print.truffle_grade <- function(x, ...) {
  r <- x$rows
  cat("Rows: ", r$n_submission, " rows submitted, ", r$n_solution,
      " expected\n", sep = "")
  show_ids <- function(label, ids) {
    if (length(ids)) {
      shown <- paste(utils::head(ids, 10), collapse = ", ")
      if (length(ids) > 10) shown <- paste0(shown, ", ...")
      cat("  ", label, " (", length(ids), "): ", shown, "\n", sep = "")
    }
  }
  show_ids("missing (wrongly excluded?)", r$missing_ids)
  show_ids("extra (should have been excluded?)", r$extra_ids)
  show_ids("duplicated ids", r$duplicated_ids)
  if (!length(c(r$missing_ids, r$extra_ids, r$duplicated_ids))) {
    cat("  all correct\n")
  }
  cat("Columns:\n")
  if (length(x$columns$missing)) {
    cat("  missing:", paste(x$columns$missing, collapse = ", "), "\n")
  }
  if (length(x$columns$extra)) {
    cat("  extra:", paste(x$columns$extra, collapse = ", "), "\n")
  }
  if (!length(c(x$columns$missing, x$columns$extra))) {
    cat("  all correct\n")
  }
  cat("Values (in shared rows and columns):\n")
  bad <- x$cells[x$cells$wrong + x$cells$set_na + x$cells$filled_na > 0, ,
                 drop = FALSE]
  if (nrow(bad)) {
    print(bad, row.names = FALSE)
  } else {
    cat("  all correct\n")
  }
  if (!is.null(x$results)) {
    cat("Results:\n")
    res <- x$results
    res[c("solution", "submission", "difference")] <-
      lapply(res[c("solution", "submission", "difference")], signif, 3)
    print(res, row.names = FALSE)
  }
  invisible(x)
}
