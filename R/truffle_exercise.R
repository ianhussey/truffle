#' Create a Data-Cleaning Exercise
#'
#' Generates a complete data-cleaning exercise in one call: clean data, a
#' dirty version from [dirt_preset()], the ideally cleaned solution, the
#' answer key, a written brief and a codebook. Optionally writes the files
#' to a folder, keeping what students get apart from what the instructor
#' keeps (see `dir`).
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
#' The `design` sets the study:
#' \describe{
#'   \item{`"between"`}{an experiment with two (sometimes three) conditions
#'     and one or two questionnaires, from [truffle_likert()]; the task ends
#'     in comparing the conditions.}
#'   \item{`"crosssectional"`}{a survey with two or three questionnaires and
#'     no conditions, from [truffle_likert()]; the task ends in the
#'     correlations between the scales.}
#'   \item{`"prepost"`}{a randomized pre-post (mixed) design with one or two
#'     questionnaires answered twice, from [truffle_prepost()]; the task ends
#'     in comparing the change between the conditions.}
#'   \item{`"rt"`}{a within-participants reaction-time experiment with one
#'     row per trial, from [truffle_rt_trials()]; the task ends in the
#'     effect of condition on reaction times, after excluding error trials
#'     and implausible reaction times.}
#' }
#' Demographics from [truffle_demographics()] are added to all designs
#' except `"rt"`.
#'
#' @param design One of `"between"` (default), `"crosssectional"`,
#'   `"prepost"` or `"rt"`; see Details.
#' @param n_per_condition Participants per condition. Default 60. For
#'   `"crosssectional"`, the number of participants; for `"rt"`, the number
#'   of participants, who each do both conditions.
#' @param difficulty One of `"easy"`, `"medium"` or `"hard"`; see
#'   [dirt_preset()]. At `"medium"` the file also has note lines above the
#'   header; at `"hard"` it also uses semicolons, decimal commas and a
#'   Latin-1 encoding.
#' @param randomize Logical. Draw the study parameters at random? If `FALSE`,
#'   the exercise has one 5-item scale with 7 response options, conditions
#'   `"control"` and `"treatment"`, and d = 0.5.
#' @param seed Integer seed. Default `NULL` draws one, which is stored in
#'   the result so the exercise can be regenerated; the global random state
#'   is then left as it was after drawing it.
#' @param student_ids Optional vector of student ids (e.g., names or
#'   numbers). One exercise is generated per student, with a seed derived
#'   from `seed` and the id.
#' @param dir Optional folder to write the files to, created if needed. It
#'   gets two subfolders: `student/`, with only what students get
#'   (`data.csv`, `brief.md` and `codebook.csv`), and `instructor/`, with the
#'   solution (`solution.csv`), the answer key (`key.rds`) and the whole
#'   exercise (`exercise.rds`, for grading with [truffle_grade()] or
#'   [truffle_grade_class()] later).
#'   With `student_ids`, each of the two has
#'   one subfolder per student, e.g. `student/anna/` and `instructor/anna/`,
#'   so the whole `student/` folder can be handed out.
#' @param ... Further arguments passed to the data generator
#'   ([truffle_likert()], [truffle_prepost()] or [truffle_rt_trials()]; e.g.,
#'   `scales = "PHQ9"` or `approx_d_between_groups = 0.3`), which override
#'   the randomized values.
#'
#' @return A list of class `"truffle_exercise"` with `dirty` (a plain data
#'   frame without attributes, so it carries none of the answers),
#'   `solution`, `key` (see [truffle_key()]), `log` (the record of the dirt,
#'   see [dirt_log()]), `brief` (character lines), `codebook` (a data frame),
#'   `design`, `difficulty`, `seed`, `student_id` and `files` (the paths
#'   written, if any). With `student_ids`, a named list of these, one per
#'   student. The brief does not give the seed, because the seed regenerates
#'   the solution.
#' @seealso [truffle_grade()] to grade a cleaned dataset; [dirt_preset()].
#' @examples
#' ex <- truffle_exercise(n_per_condition = 40, difficulty = "medium", seed = 1)
#' ex
#' head(ex$dirty)
#' ex$codebook
#'
#' # other designs
#' pp <- truffle_exercise("prepost", n_per_condition = 30, seed = 1)
#' cat(pp$brief, sep = "\n")
#' rt <- truffle_exercise("rt", n_per_condition = 20, seed = 1)
#' head(rt$dirty)
#'
#' # one version per student, written to a folder
#' dir <- file.path(tempdir(), "exercise")
#' exs <- truffle_exercise(n_per_condition = 40, seed = 1,
#'                         student_ids = c("anna", "ben"), dir = dir)
#' list.files(dir, recursive = TRUE)  # hand out only dir/student/
#' unlink(dir, recursive = TRUE)
#' @export
truffle_exercise <- function(design = c("between", "crosssectional",
                                        "prepost", "rt"),
                             n_per_condition = 60,
                             difficulty = c("easy", "medium", "hard"),
                             randomize = TRUE,
                             student_ids = NULL,
                             dir = NULL,
                             seed = NULL,
                             ...) {
  design <- match.arg(design)
  difficulty <- match.arg(difficulty)
  if (is.null(seed)) {
    # draw a seed to store with the exercise, then leave the caller's random
    # state as it was after the draw
    seed <- sample.int(1e6, 1)
    old_rng <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old_rng, envir = globalenv()), add = TRUE)
  }
  if (!is.null(student_ids)) {
    student_ids <- as.character(student_ids)
    if (anyDuplicated(student_ids)) stop("`student_ids` must be unique.")
    out <- lapply(student_ids, function(s) {
      ex <- truffle_exercise(
        design = design, n_per_condition = n_per_condition, difficulty = difficulty,
        randomize = randomize, seed = .student_seed(seed, s), ...
      )
      ex$student_id <- s
      ex$brief <- .exercise_brief(ex)
      if (!is.null(dir)) {
        ex$files <- .write_exercise(ex, file.path(dir, "student", s),
                                    file.path(dir, "instructor", s))
      }
      ex
    })
    names(out) <- student_ids
    return(out)
  }

  set.seed(seed)
  args <- .exercise_design(design, randomize, difficulty)
  if (design == "rt") {
    args$n_participants <- n_per_condition
  } else {
    args$n_per_condition <- n_per_condition
  }
  user <- list(...)
  if (!is.null(user$scales)) {
    args[c("n_items", "n_levels", "alpha", "prefixes", "reverse_items")] <- NULL
  }
  args[names(user)] <- user
  args$seed <- NULL
  generator <- switch(design, prepost = truffle_prepost,
                      rt = truffle_rt_trials, truffle_likert)
  clean <- do.call(generator, args)
  if (design != "rt") {
    clean <- truffle_demographics(clean)
  }
  dirty <- dirt_preset(clean, difficulty)
  solution <- attr(dirty, "solution", exact = TRUE)
  log <- dirt_log(dirty)
  # the data students get carry no attributes: they would hold the answers
  dirty <- data.frame(dirty, check.names = FALSE, stringsAsFactors = FALSE)
  attributes(dirty) <- attributes(dirty)[c("names", "row.names", "class")]
  key <- truffle_key(clean)

  ex <- structure(list(
    dirty = dirty,
    solution = solution,
    key = key,
    log = log,
    brief = character(0),
    codebook = NULL,
    design = design,
    difficulty = difficulty,
    seed = seed,
    student_id = NULL,
    file_format = .exercise_file_format(difficulty, randomize),
    files = character(0)
  ), class = "truffle_exercise")
  ex$codebook <- .exercise_codebook(ex)
  ex$brief <- .exercise_brief(ex)
  if (!is.null(dir)) {
    ex$files <- .write_exercise(ex, file.path(dir, "student"),
                                file.path(dir, "instructor"))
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
.exercise_design <- function(design, randomize, difficulty) {
  if (design == "rt") {
    if (!randomize) return(list())
    conds <- list(c("congruent", "incongruent"), c("compatible", "incompatible"),
                  c("neutral", "negative"), c("valid", "invalid"),
                  c("repeat", "switch"))
    return(list(
      n_trials = sample(c(20, 30, 40), 1),
      condition_names = conds[[sample.int(length(conds), 1)]],
      effect_ms = if (stats::runif(1) < .2) 0 else round(stats::runif(1, 20, 80)),
      p_error = round(stats::runif(1, .02, .08), 2),
      p_fast = .01,
      p_slow = round(stats::runif(1, .005, .02), 3)
    ))
  }
  if (!randomize) {
    return(switch(design,
      crosssectional = list(study_design = "crosssectional", n_items = c(5, 5),
                            n_levels = 7, r_among_outcomes = 0.3),
      prepost = list(n_items = 5, n_levels = 7, approx_d_change = 0.5,
                     condition_names = c("control", "treatment")),
      list(study_design = "factorial_between2", n_items = 5,
           n_levels = 7, approx_d_between_groups = 0.5,
           condition_names = c("control", "treatment"))
    ))
  }
  reverse <- function() if (difficulty == "easy") NULL else sample(0:1, 1)
  if (design == "crosssectional") {
    k <- sample(2:3, 1)
    return(list(
      study_design = "crosssectional",
      n_items = sample(4:8, k, replace = TRUE),
      n_levels = sample(c(5, 7), 1),
      alpha = round(stats::runif(k, .7, .9), 2),
      r_among_outcomes = round(stats::runif(1, 0, .5), 2),
      reverse_items = reverse()
    ))
  }
  k <- sample(1:2, 1)
  n_items <- sample(4:8, k, replace = TRUE)
  conds <- list(c("control", "treatment"), c("control", "intervention"),
                c("waitlist", "therapy"), c("placebo", "drug"),
                c("neutral", "mindfulness"))
  condition_names <- conds[[sample.int(length(conds), 1)]]
  if (design == "prepost") {
    d_change <- round(stats::runif(k, .2, .8), 2)
    d_change[stats::runif(k) < .2] <- 0
    return(list(
      n_items = n_items,
      n_levels = sample(c(5, 7), 1),
      alpha = round(stats::runif(k, .7, .9), 2),
      r_prepost = round(stats::runif(1, .4, .7), 2),
      approx_d_change = d_change,
      d_time = round(stats::runif(1, 0, .3), 2),
      reverse_items = reverse(),
      condition_names = condition_names
    ))
  }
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
    reverse_items = reverse(),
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
  n_lv <- if (is.null(key$targets$n_levels)) NULL else
    stats::setNames(key$targets$n_levels, key$targets$scale)
  desc <- function(col) {
    if (col == "id") {
      return(c("Participant id",
               if (ex$design == "rt") "whole number" else "whole number, unique"))
    }
    if (col == "age") return(c("Age in years", "18 to 45"))
    if (col == "gender") {
      return(c("Gender", "male, female, nonbinary"))
    }
    if (col == "condition") {
      conds <- if (ex$design == "rt") {
        sub("^mean_", "", grep("^mean_", names(key$results), value = TRUE))
      } else {
        names(key$n)
      }
      return(c("Experimental condition", paste(conds, collapse = ", ")))
    }
    if (col == "completion_time") {
      return(c("Time to complete the survey", "milliseconds"))
    }
    if (col == "date") return(c("Date of participation", "2022-01-01 to 2025-12-31"))
    if (col == "trial") return(c("Trial number within participant", "whole number"))
    if (col == "rt") return(c("Reaction time", "milliseconds"))
    if (col == "correct") return(c("Response accuracy", "1 = correct, 0 = error"))
    j <- match(col, key$items$item)
    if (!is.na(j)) {
      sc <- key$items$scale[j]
      rev <- if (key$items$reversed[j]) ", reverse-keyed" else ""
      if (!is.null(key$items$time)) {
        rev <- paste0(rev, ", ", key$items$time[j], "-test")
      }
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
  checks <- ex$log$checks
  if (!is.null(checks)) {
    for (i in seq_len(nrow(checks$attention))) {
      rows[[length(rows) + 1]] <- data.frame(
        variable = checks$attention$column[i],
        description = paste0("Attention check: \"Please select ",
                             checks$attention$instructed[i], "\""),
        values = "exclude participants who did not")
    }
    if ("manipulation_check" %in% ex$log$name_map$old) {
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
  if (ex$design == "rt") return(.exercise_brief_rt(ex))
  conds <- if (ex$design == "crosssectional") character(0) else names(key$n)
  scales <- key$targets$scale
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
      if (length(conds)) {
        "Harmonize the condition labels, dates and completion times."
      } else {
        "Harmonize the dates and completion times."
      },
      if (length(conds)) {
        "Exclude participants who failed an attention or manipulation check."
      } else {
        "Exclude participants who failed an attention check."
      })
  }
  if (any(key$items$reversed)) {
    steps <- c(steps, "Reverse-score the reverse-keyed items before computing sum scores.")
  }
  scale_list <- paste(scales, collapse = ", ")
  analysis <- switch(ex$design,
    crosssectional = paste0("Compute the sum score of each scale (", scale_list,
                            ") and the correlations between them, with ",
                            "Cronbach's alpha for each scale."),
    prepost = paste0("Compute the sum score of each scale (", scale_list,
                     ") at each time point, and compare the change from ",
                     "pre to post between the conditions."),
    paste0("Compute the sum score of each scale (", scale_list,
           ") and compare the conditions (",
           if (length(conds) == 2) "Cohen's d and a t-test" else "one-way ANOVA",
           ").")
  )
  steps <- c(steps, analysis)
  questionnaires <- paste0(
    length(scales), if (length(scales) == 1) " questionnaire" else " questionnaires",
    " (", paste0(scales, " with ", key$targets$n_items, " items", collapse = "; "),
    ")")
  design_text <- switch(ex$design,
    crosssectional = paste0("Participants answered ", questionnaires, "."),
    prepost = paste0("Participants were randomly assigned to one of ", length(conds),
                     " conditions (", paste(conds, collapse = ", "), ") and answered ",
                     questionnaires, " twice: before (pre) and after (post) the ",
                     "intervention."),
    paste0("Participants were randomly assigned to one of ", length(conds),
           " conditions (", paste(conds, collapse = ", "), ") and answered ",
           questionnaires, ".")
  )
  .brief_lines(ex, design_text, steps)
}

.exercise_brief_rt <- function(ex) {
  key <- ex$key
  conds <- sub("^mean_", "", grep("^mean_", names(key$results), value = TRUE))
  steps <- c(
    "Import the data file. Check that every row and column was read correctly.",
    "Give the columns the names in the codebook.",
    "Remove duplicated trials and any rows that are not from real participants.",
    "Recode reaction times to numbers in milliseconds, and recode values that are impossible or that code missing data as NA.",
    "Keep every real trial in the cleaned data, including errors and very fast or slow responses."
  )
  if (ex$difficulty != "easy") {
    steps <- c(steps,
      "Harmonize the condition labels and recode accuracy to 1 (correct) and 0 (error).")
  }
  steps <- c(steps,
    paste0("For the analysis, use correct trials with reaction times from 150 to ",
           "2500 ms. Compute each participant's mean reaction time per condition ",
           "and compare the conditions (", conds[2], " minus ", conds[1],
           ") with a paired t-test and Cohen's d_z."))
  design_text <- paste0(
    "Each participant did ", key$targets$n_trials, " trials in each of two ",
    "conditions (", paste(conds, collapse = ", "), "), in random order. ",
    "There is one row per trial.")
  .brief_lines(ex, design_text, steps)
}

.brief_lines <- function(ex, design_text, steps) {
  c(
    "# Data-cleaning exercise",
    "",
    design_text,
    "The data are messy. Clean them so that they match the codebook, then analyze them.",
    "",
    paste0("Difficulty: ", ex$difficulty, ".",
           if (!is.null(ex$student_id)) paste0(" Student: ", ex$student_id, ".")),
    "",
    "## Steps",
    "",
    paste0(seq_along(steps), ". ", steps)
  )
}

# Write the student's files and the instructor's files to separate folders
.write_exercise <- function(ex, student_dir, instructor_dir) {
  dir.create(student_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(instructor_dir, recursive = TRUE, showWarnings = FALSE)
  fmt <- ex$file_format
  paths <- c(
    data = file.path(student_dir, "data.csv"),
    brief = file.path(student_dir, "brief.md"),
    codebook = file.path(student_dir, "codebook.csv"),
    solution = file.path(instructor_dir, "solution.csv"),
    key = file.path(instructor_dir, "key.rds"),
    exercise = file.path(instructor_dir, "exercise.rds")
  )
  write_dirty(ex$dirty, paths[["data"]], headers = fmt$headers,
              delim = fmt$delim, decimal_mark = fmt$decimal_mark,
              encoding = fmt$encoding)
  writeLines(ex$brief, paths[["brief"]])
  write_dirty(ex$codebook, paths[["codebook"]])
  write_dirty(ex$solution, paths[["solution"]])
  saveRDS(ex$key, paths[["key"]])
  ex$files <- unname(paths)
  saveRDS(ex, paths[["exercise"]])
  unname(paths)
}

#' @export
print.truffle_exercise <- function(x, ...) {
  cat("<truffle exercise> design: ", x$design, ", difficulty: ", x$difficulty,
      ", seed: ", x$seed,
      "\n", sep = "")
  cat("  dirty: ", nrow(x$dirty), " rows x ", ncol(x$dirty), " columns; ",
      "solution: ", nrow(x$solution), " rows x ", ncol(x$solution),
      " columns\n", sep = "")
  if (length(x$files)) {
    cat("  for students:", paste(x$files[1:3], collapse = ", "), "\n")
    cat("  for the instructor:", paste(x$files[4:6], collapse = ", "), "\n")
  }
  cat("Use $dirty, $brief, $codebook; grade with truffle_grade(cleaned, x).\n")
  invisible(x)
}
