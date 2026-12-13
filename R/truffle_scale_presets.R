#' Scale Presets Modeled on Common Questionnaires
#'
#' Returns the structure of a few widely used questionnaires, for use with
#' `truffle_likert(scales = ...)`, so generated data look like real
#' instruments: the same number of items and response options, a typical
#' Cronbach's alpha, and the same positions of reverse-keyed items. Only the
#' structure is used; no item wording is included, and response options are
#' always numbered from 1 (e.g., 1 to 4 rather than 0 to 3).
#'
#' @return A data frame with columns `scale` (the name used in `scales` and
#'   as the column prefix), `description`, `n_items`, `n_levels`, `alpha`,
#'   and `reversed` (a list column of reverse-keyed item numbers).
#' @examples
#' truffle_scale_presets()[, 1:5]
#'
#' dat <- truffle_likert(scales = c("PHQ9", "GAD7"), n_per_condition = 50,
#'                       seed = 1)
#' names(dat)
#' @export
truffle_scale_presets <- function() {
  out <- data.frame(
    scale = c("PHQ9", "GAD7", "BDI2", "RSES", "PSS10", "SWLS", "BFIE"),
    description = c(
      "Depression, PHQ-9-like",
      "Generalised anxiety, GAD-7-like",
      "Depression, BDI-II-like",
      "Self-esteem, Rosenberg-like",
      "Perceived stress, PSS-10-like",
      "Satisfaction with life, SWLS-like",
      "Extraversion, BFI-like"
    ),
    n_items = c(9L, 7L, 21L, 10L, 10L, 5L, 8L),
    n_levels = c(4L, 4L, 4L, 4L, 5L, 7L, 5L),
    alpha = c(.89, .92, .91, .88, .85, .87, .86),
    stringsAsFactors = FALSE
  )
  out$reversed <- list(
    integer(0), integer(0), integer(0),
    c(2L, 5L, 6L, 8L, 9L),
    c(4L, 5L, 7L, 8L),
    integer(0),
    c(2L, 5L, 7L)
  )
  out
}
