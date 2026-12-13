#' Collect the Records Left by Dirt Functions
#'
#' Many `dirt_` functions record what they did in an attribute of their
#' output, e.g. the original column names (`dirt_colnames()`), which rows
#' are duplicates (`dirt_duplicates()`), the true dates (`dirt_dates()`), or
#' which participants were careless (`dirt_careless()`). `dirt_log()`
#' collects all of these into one list, as the instructor's record of the
#' dirt in a dataset.
#'
#' Row numbers in the records refer to the data as they were right after
#' that step; steps that add or remove rows later (e.g., `dirt_duplicates()`
#' or `dirt_test_rows()`) shift them. Some operations, such as
#' `dplyr::bind_rows()` or writing to a file, drop attributes, so call
#' `dirt_log()` before those.
#'
#' @param .data A data frame (or the character vector returned by
#'   [dirt_header_rows()]) that has passed through `dirt_` functions, or an
#'   exercise from [truffle_exercise()], whose `dirty` data carry no
#'   attributes and whose record is kept in its `log`.
#'
#' @return A named list with one element per record found, out of:
#'   `name_map`, `duplicates`, `true_dates`, `date_formats`, `careless`,
#'   `checks`, `test_rows`, `value_labels`, `survey_export`, `demographics`,
#'   `missing_codes`, `untidy_pattern`, `impossible_kinds` and
#'   `header_lines`. An empty list if there are none.
#' @seealso [truffle_key()] for the answer key of the clean data.
#' @examples
#' dat <- truffle_likert(n_per_condition = 20, n_items = 4, seed = 1) |>
#'   truffle_demographics() |>
#'   dirt_demographics(gender_coding = "random", seed = 1) |>
#'   dirt_missingness(pool = "random", seed = 1) |>
#'   dirt_careless(prop = 0.1, seed = 1) |>
#'   dirt_colnames(seed = 1)
#' str(dirt_log(dat), max.level = 1)
#' @export
dirt_log <- function(.data) {
  if (inherits(.data, "truffle_exercise")) {
    return(.data$log)
  }
  fields <- c("name_map", "duplicates", "true_dates", "date_formats",
              "careless", "checks", "test_rows", "value_labels",
              "survey_export", "demographics", "missing_codes",
              "untidy_pattern", "impossible_kinds", "header_lines")
  out <- lapply(fields, function(f) attr(.data, f, exact = TRUE))
  names(out) <- fields
  out[!vapply(out, is.null, logical(1))]
}
