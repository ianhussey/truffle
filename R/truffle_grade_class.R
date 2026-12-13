#' Grade a Whole Class at Once
#'
#' Grades every student's cleaned data against their own version of an
#' exercise (from `truffle_exercise(student_ids = )`) with [truffle_grade()],
#' and returns one row and one score per student.
#'
#' Submissions are matched to students by id. In a folder, a student's file
#' is one whose name contains the id as a separate word (e.g., `anna.csv`,
#' `anna_cleaned.csv` or `cleaned-anna.csv` for `anna`), or the only data
#' file in a subfolder named after the id (`anna/cleaned.csv`). Ids are
#' matched ignoring case. A student with no file, or more than one, gets a
#' note instead of a score. Rename the columns to the names in the codebook before
#' submitting: columns are matched by name.
#'
#' The score is a rough guide for the instructor, not a mark: the mean of
#' four shares, each from 0 to 1, times 100.
#' \describe{
#'   \item{`rows`}{1 minus the share of rows that are missing, extra or
#'     duplicated, relative to the solution's number of rows (at least 0).}
#'   \item{`columns`}{the share of the solution's columns (other than the
#'     id) that are present.}
#'   \item{`cells`}{the share of compared cells that match the solution
#'     (values set to `NA` where the solution has a value count as half
#'     right, because that can be a defensible choice).}
#'   \item{`results`}{the share of the main results (see [truffle_grade()])
#'     within 2% of the correct value (or 0.02 for values below 1). Left out
#'     when there are no results to compare.}
#' }
#'
#' @param submissions A folder of submissions (see Details), or a named list
#'   of data frames, named by student id.
#' @param exercises The exercises: the named list returned by
#'   `truffle_exercise(student_ids = )`, or the `instructor` folder that it
#'   wrote (with one subfolder per student holding `exercise.rds`).
#' @param read Function to read one submission file into a data frame.
#'   Default: [utils::read.csv()] for `.csv` and `.tsv` files (with
#'   `check.names = FALSE`), and [readRDS()] for `.rds` files.
#' @param pattern Regular expression for the submission files in a folder.
#'   Default `"\\\\.(csv|tsv|rds)$"`.
#' @param ... Further arguments passed to [truffle_grade()], e.g. `tolerance`.
#'
#' @return A data frame with one row per student: `student`, `file` (the
#'   name of the submission file, if any), the shares `rows`, `columns`, `cells` and
#'   `results`, the `score` (0 to 100), the counts `missing_rows`,
#'   `extra_rows`, `duplicated_rows` and `wrong_cells`, and a `note` (e.g.,
#'   "no submission"). Its attribute `"grades"` holds each student's full
#'   [truffle_grade()] report.
#' @seealso [truffle_exercise()], [truffle_grade()]
#' @examples
#' exs <- truffle_exercise(n_per_condition = 30, seed = 1,
#'                         student_ids = c("anna", "ben", "chloe"))
#'
#' # anna hands in the solution, ben the dirty data with the names fixed,
#' # chloe nothing
#' ben <- exs$ben$dirty
#' map <- dirt_log(exs$ben)$name_map
#' names(ben) <- map$old[match(names(ben), map$new)]
#' subs <- list(anna = exs$anna$solution, ben = ben)
#' truffle_grade_class(subs, exs)
#'
#' # the same from files
#' dir <- file.path(tempdir(), "submissions")
#' dir.create(dir)
#' write.csv(subs$anna, file.path(dir, "anna_cleaned.csv"), row.names = FALSE)
#' write.csv(subs$ben, file.path(dir, "Ben.csv"), row.names = FALSE)
#' grades <- truffle_grade_class(dir, exs)
#' grades[c("student", "file", "score", "note")]
#' attr(grades, "grades")$ben
#' unlink(dir, recursive = TRUE)
#' @export
truffle_grade_class <- function(submissions, exercises, read = NULL,
                                pattern = "\\.(csv|tsv|rds)$", ...) {
  exercises <- .class_exercises(exercises)
  ids <- names(exercises)
  if (is.null(read)) read <- .read_submission

  if (is.character(submissions) && length(submissions) == 1L) {
    if (!dir.exists(submissions)) {
      stop("Folder not found: ", submissions)
    }
    files <- .match_submissions(submissions, ids, pattern)
  } else if (is.list(submissions) && !is.data.frame(submissions)) {
    if (is.null(names(submissions)) || any(names(submissions) == "")) {
      stop("`submissions` must be a named list (by student id) or a folder.")
    }
    files <- lapply(ids, function(id) {
      j <- which(tolower(names(submissions)) == tolower(id))
      if (length(j) == 1L) submissions[[j]] else character(0)
    })
    names(files) <- ids
  } else {
    stop("`submissions` must be a folder or a named list of data frames.")
  }

  grades <- list()
  rows <- lapply(ids, function(id) {
    f <- files[[id]]
    out <- data.frame(student = id, file = NA_character_, rows = NA_real_,
                      columns = NA_real_, cells = NA_real_, results = NA_real_,
                      score = NA_real_, missing_rows = NA_integer_,
                      extra_rows = NA_integer_, duplicated_rows = NA_integer_,
                      wrong_cells = NA_integer_, note = "",
                      stringsAsFactors = FALSE)
    if (is.character(f)) {
      if (length(f) == 0L) {
        out$note <- "no submission"
        return(out)
      }
      if (length(f) > 1L) {
        out$note <- paste("several files:", paste(basename(f), collapse = ", "))
        return(out)
      }
      out$file <- basename(f)
      sub <- tryCatch(read(f), error = function(e) e)
      if (inherits(sub, "error")) {
        out$note <- paste("could not read the file:", conditionMessage(sub))
        return(out)
      }
    } else {
      sub <- f
    }
    if (!is.data.frame(sub)) {
      out$note <- "the submission is not a data frame"
      return(out)
    }
    g <- tryCatch(truffle_grade(sub, exercises[[id]], ...),
                  error = function(e) e)
    if (inherits(g, "error")) {
      out$note <- conditionMessage(g)
      return(out)
    }
    grades[[id]] <<- g
    cbind(out[c("student", "file")], .grade_score(g), note = "",
          stringsAsFactors = FALSE)
  })
  res <- do.call(rbind, rows)
  rownames(res) <- NULL
  attr(res, "grades") <- grades
  res
}

# The exercises as a named list, from the list or from the instructor folder
.class_exercises <- function(exercises) {
  if (is.character(exercises) && length(exercises) == 1L) {
    if (!dir.exists(exercises)) stop("Folder not found: ", exercises)
    rds <- file.path(list.dirs(exercises, recursive = FALSE), "exercise.rds")
    rds <- rds[file.exists(rds)]
    if (length(rds) == 0L) {
      stop("No `<student>/exercise.rds` files in ", exercises,
           ". Use the `instructor` folder written by truffle_exercise().")
    }
    out <- lapply(rds, readRDS)
    names(out) <- basename(dirname(rds))
    return(out)
  }
  if (inherits(exercises, "truffle_exercise") || !is.list(exercises) ||
      is.null(names(exercises)) ||
      !all(vapply(exercises, inherits, logical(1), "truffle_exercise"))) {
    stop("`exercises` must be the named list from ",
         "truffle_exercise(student_ids = ) or its `instructor` folder.")
  }
  exercises
}

# Submission files per student id
.match_submissions <- function(dir, ids, pattern) {
  all <- list.files(dir, pattern = pattern, recursive = TRUE, full.names = TRUE,
                    ignore.case = TRUE)
  rel <- substring(all, nchar(dir) + 2L)
  top <- !grepl("/", rel, fixed = TRUE)
  out <- lapply(ids, function(id) {
    esc <- gsub("([][{}()+*^$|\\\\.?])", "\\\\\\1", tolower(id))
    word <- paste0("(^|[^a-z0-9])", esc, "([^a-z0-9]|$)")
    stem <- tolower(sub("\\.[^.]*$", "", basename(rel)))
    in_top <- all[top & grepl(word, stem, perl = TRUE)]
    in_sub <- all[!top & tolower(sub("/.*$", "", rel)) == tolower(id)]
    c(in_top, in_sub)
  })
  names(out) <- ids
  out
}

.read_submission <- function(file) {
  if (grepl("\\.rds$", file, ignore.case = TRUE)) {
    return(readRDS(file))
  }
  sep <- if (grepl("\\.tsv$", file, ignore.case = TRUE)) "\t" else ","
  utils::read.csv(file, sep = sep, check.names = FALSE,
                  stringsAsFactors = FALSE, na.strings = c("NA", ""))
}

# Shares and counts for one truffle_grade() report
.grade_score <- function(g) {
  r <- g$rows
  n_sol <- max(1, r$n_solution)
  bad_rows <- length(r$missing_ids) + length(r$extra_ids) +
    length(r$duplicated_ids)
  rows <- max(0, 1 - bad_rows / n_sol)
  n_shared <- nrow(g$cells)
  columns <- n_shared / max(1, n_shared + length(g$columns$missing))
  cmp <- sum(g$cells$compared)
  cells <- if (cmp > 0) {
    (sum(g$cells$match) + .5 * sum(g$cells$set_na)) / cmp
  } else {
    0
  }
  results <- NA_real_
  if (!is.null(g$results) && nrow(g$results) > 0L) {
    tol <- pmax(abs(g$results$solution) * .02, .02)
    ok <- !is.na(g$results$difference) & abs(g$results$difference) <= tol
    results <- mean(ok)
  }
  shares <- c(rows = rows, columns = columns, cells = cells, results = results)
  data.frame(
    rows = round(rows, 3), columns = round(columns, 3),
    cells = round(cells, 3), results = round(results, 3),
    score = round(100 * mean(shares, na.rm = TRUE), 1),
    missing_rows = length(r$missing_ids), extra_rows = length(r$extra_ids),
    duplicated_rows = length(r$duplicated_ids),
    wrong_cells = sum(g$cells$wrong)
  )
}
