#' Create a Data-Cleaning Exercise
#'
#' Generates a complete data-cleaning exercise in one call: clean data from
#' [truffle_likert()] and [truffle_demographics()], a dirty version from
#' [dirt_preset()], the ideally cleaned solution, the answer key, a written
#' brief and a codebook. Optionally writes the files a student receives (the
#' dirty data, the brief and the codebook) to a folder, with the solution in
#' a separate subfolder.
#'
#' With `randomize = TRUE` (the default), the study is drawn at random within
#' sensible limits: the number of scales and items, response options,
#' reverse-keyed items, condition names, the effect size (sometimes zero),
#' and (with the dirt) which kinds of dirt appear and how the file is
#' formatted. So each new seed gives a different exercise, for repeated
#' practice, and with `student_ids` every student gets their own version of
#' the same exercise, which can be regenerated from the seed and the
#' student's id for grading with [truffle_grade()].
#'
#' @param n_per_condition Participants per condition. Default 60.
#' @param difficulty One of `"easy"`, `"medium"` or `"hard"`; see
#'   [dirt_preset()]. At `"medium"` the file also has note lines above the
#'   header; at `"hard"` it also uses semicolons, decimal commas and a
#'   Latin-1 encoding.
#' @param randomize Logical. Draw the study parameters at random? If `FALSE`,
#'   the exercise has one 5-item scale with 7 response options, conditions
#'   `"control"` and `"treatment"`, and d = 0.5.
#' @param seed Integer seed. Default `NULL` draws one, which is stored in
#'   the result so the exercise can be regenerated.
#' @param student_ids Optional vector of student ids (e.g., names or
#'   numbers). One exercise is generated per student, with a seed derived
#'   from `seed` and the id.
#' @param dir Optional folder to write the files to (one subfolder per
#'   student when `student_ids` is given). The folder is created if needed.
#' @param ... Further arguments passed to [truffle_likert()] (e.g.,
#'   `scales = "PHQ9"` or `approx_d_between_groups = 0.3`), which override
#'   the randomized values.
#'
#' @return A list of class `"truffle_exercise"` with `dirty`, `solution`,
#'   `key` (see [truffle_key()]), `brief` (character lines),
#'   `codebook` (a data frame), `difficulty`, `seed` and `files` (the paths
#'   written, if any). With `student_ids`, a named list of these, one per
#'   student.
#' @seealso [truffle_grade()] to grade a cleaned dataset; [dirt_preset()].
#' @examples
#' ex <- truffle_exercise(n_per_condition = 40, difficulty = "medium", seed = 1)
#' ex
#' head(ex$dirty)
#' ex$codebook
#'
#' # one version per student, written to a folder
#' dir <- file.path(tempdir(), "exercise")
#' exs <- truffle_exercise(n_per_condition = 40, seed = 1,
#'                         student_ids = c("anna", "ben"), dir = dir)
#' list.files(dir, recursive = TRUE)
#' unlink(dir, recursive = TRUE)
#' @export
truffle_exercise <- function(n_per_condition = 60,
                             difficulty = c("easy", "medium", "hard"),
                             randomize = TRUE,
                             seed = NULL,
                             student_ids = NULL,
                             dir = NULL,
                             ...) {
  difficulty <- match.arg(difficulty)
  if (is.null(seed)) {
    seed <- sample.int(1e6, 1)
  }
  if (!is.null(student_ids)) {
    student_ids <- as.character(student_ids)
    if (anyDuplicated(student_ids)) stop("`student_ids` must be unique.")
    out <- lapply(student_ids, function(s) {
      truffle_exercise(
        n_per_condition = n_per_condition, difficulty = difficulty,
        randomize = randomize, seed = .student_seed(seed, s),
        dir = if (is.null(dir)) NULL else file.path(dir, s), ...
      )
    })
    names(out) <- student_ids
    return(out)
  }

  set.seed(seed)
  args <- .exercise_design(randomize, difficulty)
  args$n_per_condition <- n_per_condition
  user <- list(...)
  if (!is.null(user$scales)) {
    args[c("n_items", "n_levels", "alpha", "prefixes", "reverse_items")] <- NULL
  }
  args[names(user)] <- user
  args$seed <- NULL
  clean <- do.call(truffle_likert, args) |> truffle_demographics()
  dirty <- dirt_preset(clean, difficulty)
  solution <- attr(dirty, "solution", exact = TRUE)
  attr(dirty, "solution") <- NULL
  key <- truffle_key(clean)

  ex <- structure(list(
    dirty = dirty,
    solution = solution,
    key = key,
    brief = character(0),
    codebook = NULL,
    difficulty = difficulty,
    seed = seed,
    file_format = .exercise_file_format(difficulty, randomize),
    files = character(0)
  ), class = "truffle_exercise")
  ex$codebook <- .exercise_codebook(ex)
  ex$brief <- .exercise_brief(ex)
  if (!is.null(dir)) {
    ex$files <- .write_exercise(ex, dir)
  }
  ex
}

# A seed per student, stable across sessions and platforms
.student_seed <- function(seed, student) {
  codes <- utf8ToInt(enc2utf8(student))
  h <- sum(codes * seq_along(codes) * 7919) + 104729 * length(codes)
  as.integer((seed * 31 + h) %% 2147483) + 1L
}

# Study parameters for an exercise
.exercise_design <- function(randomize, difficulty) {
  if (!randomize) {
    return(list(study_design = "factorial_between2", n_items = 5,
                n_levels = 7, approx_d_between_groups = 0.5,
                condition_names = c("control", "treatment")))
  }
  k <- sample(1:2, 1)
  n_items <- sample(4:8, k, replace = TRUE)
  conds <- list(c("control", "treatment"), c("control", "intervention"),
                c("waitlist", "therapy"), c("placebo", "drug"),
                c("neutral", "mindfulness"))
  condition_names <- conds[[sample.int(length(conds), 1)]]
  if (difficulty == "hard" && stats::runif(1) < .3) {
    condition_names <- c(condition_names, "active_control")
  }
  list(
    study_design = "factorial_between",
    n_items = n_items,
    n_levels = sample(c(5, 7), 1),
    alpha = round(stats::runif(k, .7, .9), 2),
    approx_d_between_groups = round(stats::runif(k, .2, .8), 2),
    p_null = .2,
    r_among_outcomes = round(stats::runif(1, 0, .5), 2),
    reverse_items = if (difficulty == "easy") NULL else sample(0:1, 1),
    condition_names = condition_names
  )
}

# How the exercise file is written
.exercise_file_format <- function(difficulty, randomize) {
  fmt <- list(headers = character(0), delim = ",", decimal_mark = ".",
              encoding = "UTF-8")
  if (difficulty != "easy") {
    fmt$headers <- if (randomize) {
      sample(c("Study data export", "Lab PC 3", "DO NOT SHARE",
               "Data collection: spring term", "Version 2 of the survey",
               "Notes: see codebook", ""), sample(1:3, 1))
    } else {
      c("Study data export", "Notes: see codebook")
    }
  }
  if (difficulty == "hard") {
    fmt$delim <- ";"
    fmt$decimal_mark <- ","
    fmt$encoding <- "latin1"
  }
  fmt
}

# Codebook: intended column names and their meaning
.exercise_codebook <- function(ex) {
  key <- ex$key
  sol <- ex$solution
  n_lv <- stats::setNames(key$targets$n_levels, key$targets$scale)
  desc <- function(col) {
    if (col == "id") return(c("Participant id", "whole number, unique"))
    if (col == "age") return(c("Age in years", "18 to 45"))
    if (col == "gender") {
      return(c("Gender", "male, female, nonbinary"))
    }
    if (col == "condition") {
      return(c("Experimental condition", paste(names(key$n), collapse = ", ")))
    }
    if (col == "completion_time") {
      return(c("Time to complete the survey", "milliseconds"))
    }
    if (col == "date") return(c("Date of participation", "2022-01-01 to 2025-12-31"))
    j <- match(col, key$items$item)
    if (!is.na(j)) {
      sc <- key$items$scale[j]
      rev <- if (key$items$reversed[j]) ", reverse-keyed" else ""
      return(c(paste0("Item of scale ", sc, rev),
               paste0("1 (strongly disagree) to ", n_lv[[sc]],
                      " (strongly agree)")))
    }
    c("", "")
  }
  rows <- lapply(names(sol), function(cc) {
    d <- desc(cc)
    data.frame(variable = cc, description = d[1], values = d[2])
  })
  checks <- attr(ex$dirty, "checks", exact = TRUE)
  if (!is.null(checks)) {
    for (i in seq_len(nrow(checks$attention))) {
      rows[[length(rows) + 1]] <- data.frame(
        variable = checks$attention$column[i],
        description = paste0("Attention check: \"Please select ",
                             checks$attention$instructed[i], "\""),
        values = "exclude participants who did not")
    }
    if ("manipulation_check" %in% dirt_log(ex$dirty)$name_map$old) {
      rows[[length(rows) + 1]] <- data.frame(
        variable = "manipulation_check",
        description = "Which condition were you in?",
        values = "exclude participants who answered wrongly")
    }
  }
  do.call(rbind, rows)
}

# The written brief for students
.exercise_brief <- function(ex) {
  key <- ex$key
  conds <- names(key$n)
  scales <- key$targets$scale
  fmt <- ex$file_format
  steps <- c(
    "Import the data file. Check that every row and column was read correctly.",
    "Give the columns the names in the codebook.",
    "Remove duplicated participants and any rows that are not real participants.",
    "Recode the demographics (age, gender) to clean values.",
    "Recode values that are impossible or that code missing data as NA.",
    "Check that every item has the range given in the codebook."
  )
  if (ex$difficulty != "easy") {
    steps <- c(steps,
      "Harmonize the condition labels, dates and completion times.",
      "Exclude participants who failed an attention or manipulation check.")
  }
  if (any(key$items$reversed)) {
    steps <- c(steps, "Reverse-score the reverse-keyed items before computing sum scores.")
  }
  steps <- c(steps,
    paste0("Compute the sum score of each scale (", paste(scales, collapse = ", "),
           ") and compare the conditions (",
           if (length(conds) == 2) "Cohen's d and a t-test" else "one-way ANOVA",
           ")."))
  c(
    "# Data-cleaning exercise",
    "",
    paste0("Participants were randomly assigned to one of ", length(conds),
           " conditions (", paste(conds, collapse = ", "), ") and answered ",
           length(scales), if (length(scales) == 1) " questionnaire" else " questionnaires",
           " (", paste0(scales, " with ", key$targets$n_items, " items",
                        collapse = "; "), ")."),
    "The data are messy. Clean them so that they match the codebook, then analyze them.",
    "",
    paste0("Difficulty: ", ex$difficulty, ". Exercise seed: ", ex$seed, "."),
    "",
    "## Steps",
    "",
    paste0(seq_along(steps), ". ", steps)
  )
}

# Write the student's files and the solution
.write_exercise <- function(ex, dir) {
  dir.create(file.path(dir, "solution"), recursive = TRUE, showWarnings = FALSE)
  fmt <- ex$file_format
  paths <- c(
    data = file.path(dir, "data.csv"),
    brief = file.path(dir, "brief.md"),
    codebook = file.path(dir, "codebook.csv"),
    solution = file.path(dir, "solution", "solution.csv"),
    key = file.path(dir, "solution", "key.rds")
  )
  write_dirty(ex$dirty, paths[["data"]], headers = fmt$headers,
              delim = fmt$delim, decimal_mark = fmt$decimal_mark,
              encoding = fmt$encoding)
  writeLines(ex$brief, paths[["brief"]])
  write_dirty(ex$codebook, paths[["codebook"]])
  write_dirty(ex$solution, paths[["solution"]])
  saveRDS(ex$key, paths[["key"]])
  unname(paths)
}

#' @export
print.truffle_exercise <- function(x, ...) {
  cat("<truffle exercise> difficulty: ", x$difficulty, ", seed: ", x$seed,
      "\n", sep = "")
  cat("  dirty: ", nrow(x$dirty), " rows x ", ncol(x$dirty), " columns; ",
      "solution: ", nrow(x$solution), " rows x ", ncol(x$solution),
      " columns\n", sep = "")
  if (length(x$files)) {
    cat("  files:", paste(basename(x$files), collapse = ", "), "\n")
  }
  cat("Use $dirty, $brief, $codebook; grade with truffle_grade(cleaned, x).\n")
  invisible(x)
}
