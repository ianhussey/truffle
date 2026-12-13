#' Write Data to a Messy File
#'
#' Writes a data frame to a delimited text file with the kinds of problems
#' that only exist in files, so students have to set the right options when
#' importing it:
#' \itemize{
#'   \item lines of notes above the header (`headers`) and below the data
#'     (`footers`, e.g. a totals line or an export notice);
#'   \item a semicolon or tab delimiter, with a comma as decimal mark
#'     (`delim`, `decimal_mark`), as in many European exports;
#'   \item a non-UTF-8 encoding such as Latin-1 (`encoding`), or a UTF-8 byte
#'     order mark (`bom`);
#'   \item Windows line endings (`eol`);
#'   \item a custom code for missing values (`na`).
#' }
#' The output of [dirt_header_rows()] (a character vector of lines) can also
#' be passed as `x`, in which case its lines are written as they are, with
#' `footers`, encoding, BOM and line endings applied.
#'
#' @param x A data frame, or a character vector of lines (e.g., from
#'   [dirt_header_rows()]).
#' @param file Path of the file to write.
#' @param headers Character vector of lines written above the column names.
#'   Default none.
#' @param footers Character vector of lines written after the data. Default
#'   none.
#' @param delim Field delimiter. Default `","`.
#' @param decimal_mark Decimal mark for numeric columns. Default `"."`. Must
#'   differ from `delim`.
#' @param na String written for missing values. Default `""`.
#' @param encoding Encoding of the file, e.g. `"UTF-8"` (default) or
#'   `"latin1"`. Characters that cannot be represented are replaced by `"?"`.
#' @param bom Logical. Start a UTF-8 file with a byte order mark? Default
#'   `FALSE`.
#' @param eol Line ending, `"\n"` (default) or `"\r\n"` (Windows).
#' @param quote Logical. Quote character fields? Default `TRUE`.
#'
#' @return The path `file`, invisibly.
#' @examples
#' dat <- data.frame(id = 1:3, name = c("Zo\u00eb", "Jos\u00e9", "Ann"),
#'                   rt = c(512.5, 1234.25, 980))
#' path <- tempfile(fileext = ".csv")
#'
#' # European export: semicolons, decimal commas, Latin-1, notes above and below
#' write_dirty(dat, path, delim = ";", decimal_mark = ",", encoding = "latin1",
#'             headers = "Export from lab PC 3", footers = "End of export")
#' readLines(path, encoding = "latin1")
#'
#' # Correct import
#' read.csv2(path, skip = 1, nrows = 3, fileEncoding = "latin1")
#'
#' # Lines from dirt_header_rows(), with a byte order mark and Windows endings
#' write_dirty(dirt_header_rows(dat), path, bom = TRUE, eol = "\r\n")
#' unlink(path)
#' @export
write_dirty <- function(
  x,
  file,
  headers = character(0),
  footers = character(0),
  delim = ",",
  decimal_mark = ".",
  na = "",
  encoding = "UTF-8",
  bom = FALSE,
  eol = "\n",
  quote = TRUE
) {
  stopifnot(is.character(file), length(file) == 1)
  if (identical(delim, decimal_mark)) {
    stop("`delim` and `decimal_mark` must differ.")
  }
  if (is.data.frame(x)) {
    lines <- .delimited_lines(as.data.frame(x), delim, decimal_mark, na, quote)
  } else if (is.character(x)) {
    lines <- x
  } else {
    stop("`x` must be a data frame or a character vector of lines.")
  }
  lines <- c(headers, lines, footers)
  txt <- paste0(paste(.utf8_bytes(lines), collapse = eol), eol)

  if (!toupper(encoding) %in% c("UTF-8", "UTF8")) {
    txt <- iconv(txt, from = "UTF-8", to = encoding, sub = "?")
    if (is.na(txt)) {
      stop("Could not convert the text to encoding '", encoding, "'.")
    }
    bytes <- charToRaw(txt)
  } else {
    bytes <- charToRaw(txt)
    if (bom) {
      bytes <- c(as.raw(c(0xef, 0xbb, 0xbf)), bytes)
    }
  }
  writeBin(bytes, file)
  invisible(file)
}

# Format a data frame as delimited lines without going through the native
# encoding, so non-ASCII text survives in any locale
.delimited_lines <- function(df, delim, decimal_mark, na, quote) {
  q <- function(v) {
    if (quote) paste0("\"", gsub("\"", "\"\"", v, fixed = TRUE, useBytes = TRUE), "\"") else v
  }
  cols <- lapply(df, function(x) {
    if (is.numeric(x)) {
      v <- as.character(x)
      if (decimal_mark != ".") v <- sub(".", decimal_mark, v, fixed = TRUE, useBytes = TRUE)
    } else if (is.logical(x)) {
      v <- as.character(x)
    } else {
      v <- q(.utf8_bytes(as.character(x)))
    }
    v[is.na(x)] <- na
    v
  })
  header <- paste(q(.utf8_bytes(names(df))), collapse = delim)
  body <- if (nrow(df) > 0) do.call(paste, c(cols, sep = delim)) else character(0)
  c(header, body)
}

# Return strings as UTF-8 bytes. Strings marked latin1 are converted; strings
# marked UTF-8 or unmarked are kept as they are (unmarked strings from a
# UTF-8 session or from "\u" escapes in a C locale are already UTF-8 bytes).
.utf8_bytes <- function(v) {
  lat <- !is.na(v) & Encoding(v) == "latin1"
  if (any(lat)) v[lat] <- iconv(v[lat], "latin1", "UTF-8")
  v
}
