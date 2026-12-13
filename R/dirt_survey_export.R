#' Format Data Like a Survey-Platform Export
#'
#' Formats a dataset the way online survey platforms commonly export
#' responses:
#' \itemize{
#'   \item metadata columns before the answers: `StartDate`, `EndDate`,
#'     `Status`, `Progress`, `Duration (in seconds)`, `Finished`,
#'     `RecordedDate` and `ResponseId`;
#'   \item preview rows from the researcher (`Status` is `"Survey
#'     Preview"`) at the top;
#'   \item incomplete responses (`Finished` is `FALSE`, `Progress` below
#'     100, later answers missing);
#'   \item two extra rows under the column names: the question text and an
#'     internal question id. These turn every column into text when read
#'     naively.
#' }
#' Students must skip or drop the extra rows, convert types, and filter out
#' previews and unfinished responses.
#'
#' @param .data A data frame.
#' @param preview_rows Number of preview rows. Default 2.
#' @param p_incomplete Proportion of participants with unfinished responses.
#'   Default 0.05.
#' @param start Date of the first response. Default `"2025-03-03"`.
#' @param header_rows Logical. Add the question-text and question-id rows?
#'   Default `TRUE`. When `TRUE`, all columns are returned as character.
#' @param labels Optional named character vector of question texts per
#'   column; others get a generated text, as in `dirt_colnames(style =
#'   "question")`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A data frame with the metadata columns followed by the columns of
#'   `.data`. The attribute `"survey_export"` records the preview and
#'   incomplete rows.
#' @examples
#' dat <- truffle_likert(n_per_condition = 5, n_items = 3, seed = 1)
#' exp <- dirt_survey_export(dat, p_incomplete = 0.2, seed = 1)
#' exp[1:5, 1:10]
#'
#' # write it out and read it back correctly: skip the two extra rows
#' path <- tempfile(fileext = ".csv")
#' utils::write.csv(exp, path, row.names = FALSE)
#' back <- utils::read.csv(path, check.names = FALSE)[-(1:2), ]
#' unlink(path)
#' @export
dirt_survey_export <- function(
  .data,
  preview_rows = 2,
  p_incomplete = 0.05,
  start = "2025-03-03",
  header_rows = TRUE,
  labels = NULL,
  seed = NULL
) {
  stopifnot(is.data.frame(.data), preview_rows >= 0,
            p_incomplete >= 0, p_incomplete <= 1)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  n <- nrow(.data)
  dat <- as.data.frame(.data)
  # columns that go missing in unfinished responses (not the assigned condition)
  answer_cols <- setdiff(names(dat), c("id", "condition"))

  # previews: copies of random rows at the top
  if (preview_rows > 0 && n > 0) {
    prev <- dat[sample.int(n, preview_rows, replace = TRUE), , drop = FALSE]
    dat <- rbind(prev, dat)
  }
  m <- nrow(dat)
  is_preview <- seq_len(m) <= preview_rows

  # unfinished responses: later answers missing
  k <- round(p_incomplete * n)
  incomplete <- integer(0)
  progress <- rep(100L, m)
  if (k > 0 && length(answer_cols) > 1) {
    incomplete <- sort(sample(which(!is_preview), k))
    for (i in incomplete) {
      stop_at <- sample.int(length(answer_cols) - 1, 1)
      for (cc in answer_cols[seq_along(answer_cols) > stop_at]) dat[[cc]][i] <- NA
      progress[i] <- as.integer(floor(100 * stop_at / length(answer_cols)))
    }
  }

  # timestamps
  t0 <- as.POSIXct(paste(start, "09:00:00"), tz = "UTC")
  starts <- t0 + cumsum(c(0, stats::rexp(m - 1, 1 / 3600)))
  if (preview_rows > 0) {
    starts[is_preview] <- t0 - stats::runif(preview_rows, 2, 7) * 86400
  }
  duration <- round(stats::rlnorm(m, log(420), .4))
  duration[is_preview] <- round(stats::runif(preview_rows, 20, 90))
  ends <- starts + duration
  fmt <- function(x) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC")

  meta <- data.frame(
    StartDate = fmt(starts),
    EndDate = fmt(ends),
    Status = ifelse(is_preview, "Survey Preview", "IP Address"),
    Progress = progress,
    `Duration (in seconds)` = duration,
    Finished = progress == 100L,
    RecordedDate = fmt(ends),
    ResponseId = paste0("R_", vapply(seq_len(m), function(i) {
      paste(sample(c(LETTERS, letters, 0:9), 15, replace = TRUE), collapse = "")
    }, character(1))),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  out <- cbind(meta, dat)
  rownames(out) <- NULL

  if (header_rows) {
    q <- .question_names(names(out), keep = character(0), labels = labels)
    q[seq_len(ncol(meta))] <- c("Start Date", "End Date", "Response Type",
                                "Progress", "Duration (in seconds)",
                                "Finished", "Recorded Date", "Response ID")
    qid <- paste0('{"ImportId":"', c(
      c("startDate", "endDate", "status", "progress", "duration",
        "finished", "recordedDate", "_recordId"),
      paste0("QID", seq_len(ncol(out) - ncol(meta)))
    ), '"}')
    out[] <- lapply(out, as.character)
    out <- rbind(as.data.frame(as.list(stats::setNames(q, names(out))),
                               check.names = FALSE, stringsAsFactors = FALSE),
                 as.data.frame(as.list(stats::setNames(qid, names(out))),
                               check.names = FALSE, stringsAsFactors = FALSE),
                 out)
    rownames(out) <- NULL
  }

  out <- .keep_attrs(out, .data)
  offset <- if (header_rows) 2L else 0L
  attr(out, "survey_export") <- list(
    preview_rows = which(is_preview) + offset,
    incomplete_rows = incomplete + offset
  )
  out
}
