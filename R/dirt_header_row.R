#' Add Undesirable Header Rows
#'
#' This function prepends arbitrary text rows above a data.frame's column names.
#' When written to disk, these rows will appear before the actual header row,
#' requiring the use of `readr::read_csv(skip = n)` to import cleanly.
#'
#' @param .data A data.frame or tibble.
#' @param headers Character vector of header rows to prepend (e.g., dates,
#'   notes), or `"random"` to draw 1 to 4 lines (sometimes including a blank
#'   line) per dataset, so the number of lines to skip differs between
#'   datasets.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return A character vector that can be written to disk with `readr::write_lines()`
#'   or a similar function. Each header row is one line of text, followed by the CSV data.
#' @seealso [write_dirty()] to write these lines, or a data frame, with footers,
#'   other delimiters, encodings and line endings.
#' @importFrom readr read_lines write_csv
#' @export
#'
#' @examples
#' dat <- data.frame(
#'   id = 1:3,
#'   score = c(10, 20, 15)
#' )
#' messy <- dirt_header_rows(dat)
#' messy
#'
#' # Write to a temporary file, then re-import by skipping the header rows
#' path <- tempfile(fileext = ".csv")
#' writeLines(messy, path)
#' read.csv(path, skip = 2)
#' unlink(path)
dirt_header_rows <- function(
  .data,
  headers = c("Study: depression RCT", "Data collected: 2025-08-17"),
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  if (!is.null(seed)) {
    set.seed(seed)
  }
  if (identical(headers, "random")) {
    pool <- c(
      paste("Exported:", format(as.Date("2025-08-17") + sample(0:120, 1))),
      "Study: wellbeing intervention", "Lab PC 3", "DO NOT SHARE",
      "Data collection: spring term", "Version 2 of the survey",
      "Notes: see codebook", "Responses", ""
    )
    headers <- sample(pool, sample(1:4, 1))
  }

  # write main data to CSV string
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  readr::write_csv(.data, tmp)
  csv_body <- readr::read_lines(tmp)

  # prepend headers
  out <- c(headers, csv_body)
  attr(out, "header_lines") <- length(headers)
  out
}
