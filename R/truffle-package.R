#' truffle: Create Teaching Datasets with Known Effects Hidden in Messy Data
#'
#' Generate datasets with known statistical effects (truffles) that students
#' must rediscover, then bury them in realistic data-processing challenges
#' (dirt) that must be cleaned first. See [truffle_likert()] for the main data
#' generator. The vignettes cover exercises and grading
#' (`vignette("truffle", package = "truffle")`), running an exercise with a
#' class (`vignette("class", package = "truffle")`), generating data
#' (`vignette("generate", package = "truffle")`) and adding dirt
#' (`vignette("dirt", package = "truffle")`).
#'
#' @section Argument conventions:
#' The same argument names mean the same thing in every function:
#' \itemize{
#'   \item `prop`: the share of rows, cells or names that a `dirt_` function
#'     changes (between 0 and 1).
#'   \item `p_*` (e.g., `p_na`, `p_fail`): the probability of one particular
#'     kind of problem, per row or per value.
#'   \item `cols` and `col_pattern`: the columns to work on, given as names
#'     (`cols`) or as a regular expression (`col_pattern`). If both are
#'     given, `col_pattern` is ignored. Functions that work on one column
#'     use `col`.
#'   \item `seed`: always the last argument (before `...`). A seed is passed
#'     to [set.seed()], so like `set.seed()` it changes the global random
#'     state, and a pipeline of `dirt_` functions with no seeds of their own
#'     is reproducible after one call to `set.seed()`. The default `NULL`
#'     leaves the random state alone.
#'   \item `n_per_condition` (for [truffle_likert()], [truffle_prepost()]
#'     and [truffle_exercise()]) and `n_participants` (for
#'     [truffle_rt_trials()]): the sample size.
#' }
#' [truffle_likert()], [truffle_prepost()] and [truffle_rt_trials()] attach
#' an answer key (see [truffle_key()]), and the `dirt_` functions record what
#' they changed (see [dirt_log()]).
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL

# Column names referenced via non-standard evaluation inside dplyr/tidyr verbs.
# Declaring them avoids spurious "no visible binding for global variable" NOTEs
# from R CMD check.
utils::globalVariables(c("age", "condition", "gender", "id", "score"))
