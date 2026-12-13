#' Make Data Untidy by Merging Variables into One Column
#'
#' Breaks Tidy Data principles by storing more than one variable in a single
#' column, so students have to separate them (e.g., with
#' `tidyr::separate_wider_delim()`).
#'
#' There are two modes:
#' \itemize{
#'   \item \strong{Merge existing columns} (`cols` given): two or more existing
#'     columns, such as `age` and `gender`, are combined into one column
#'     (e.g., `"24/female"`) and the originals are removed. Because these are
#'     variables the analysis needs, the column has to be separated again.
#'   \item \strong{Add a block/trial column} (`cols = NULL`, the default): a
#'     new column `col` is added that combines a block number and a
#'     zero-padded trial number, e.g. `"block3_trial005"`.
#' }
#'
#' @param .data A data frame.
#' @param col Name of the new column. When merging, defaults to the merged
#'   column names joined by `"_"` (e.g., `"age_gender"`); otherwise
#'   `"block_trial"`.
#' @param cols Optional character vector of two or more existing columns to
#'   merge.
#' @param sep Separator placed between the merged values. Default `"/"`.
#' @param remove Logical. Remove the merged columns? Default `TRUE`.
#' @param seed Optional integer seed for reproducibility.
#'
#' @return A data frame. When merging, the new character column takes the
#'   place of the first merged column; missing values are written as `"NA"`.
#'   Otherwise the block/trial column is added at the end.
#'
#' @examples
#' dat <- data.frame(id = 1:5)
#' dirt_untidy(dat)
#'
#' # Merge variables the analysis needs
#' dat <- truffle_demographics(data.frame(id = 1:5, condition = "control"))
#' dirt_untidy(dat, cols = c("age", "gender"))
#' dirt_untidy(dat, cols = c("condition", "gender"), sep = "-", col = "group")
#' @export
#' @importFrom dplyr mutate n row_number
#' @importFrom rlang := %||%
dirt_untidy <- function(
  .data,
  col = NULL,
  cols = NULL,
  sep = "/",
  remove = TRUE,
  seed = NULL
) {
  stopifnot(is.data.frame(.data))
  if (!is.null(seed)) {
    set.seed(seed)
  }

  if (is.null(cols)) {
    col <- col %||% "block_trial"
    return(dplyr::mutate(
      .data,
      !!col := sprintf(
        "block%d_trial%03d",
        sample(1:6, dplyr::n(), replace = TRUE),
        dplyr::row_number()
      )
    ))
  }

  if (!is.character(cols) || length(cols) < 2) {
    stop("`cols` must name two or more columns to merge.")
  }
  missing_cols <- setdiff(cols, names(.data))
  if (length(missing_cols) > 0) {
    stop("Columns not found in `.data`: ", paste(missing_cols, collapse = ", "))
  }
  col <- col %||% paste(cols, collapse = "_")

  merged <- do.call(
    paste,
    c(lapply(.data[cols], as.character), sep = sep)
  )

  before <- names(.data)[seq_len(match(cols[1], names(.data)) - 1)]
  out <- .data
  out[[col]] <- merged
  if (remove) {
    out <- out[setdiff(names(out), setdiff(cols, col))]
  }
  # put the merged column where the first merged column was
  others <- setdiff(names(out), col)
  .keep_attrs(out[append(others, col, after = sum(others %in% before))], .data)
}
