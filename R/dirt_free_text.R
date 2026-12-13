#' Add a Free-Text Comments Column
#'
#' Adds a column of free-text comments of the kind participants leave at the
#' end of a survey: many empty, some short, some with commas, quotes, line
#' breaks or accented characters that break naive CSV reading and need
#' consistent encoding.
#'
#' @param .data A data frame.
#' @param col Name of the new column. Default `"comments"`.
#' @param p_empty Proportion of empty comments. Default 0.6.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the new character column.
#' @examples
#' dat <- data.frame(id = 1:8)
#' dirt_free_text(dat, p_empty = 0.2, seed = 1)
#' @export
dirt_free_text <- function(.data, col = "comments", p_empty = 0.6, seed = NULL) {
  stopifnot(is.data.frame(.data), p_empty >= 0, p_empty <= 1)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  pool <- c(
    "none",
    "N/A",
    "no comments",
    "Thanks!",
    "Interesting study, thanks.",
    "Some questions were confusing, e.g. the one about sleep.",
    "I wasn't sure what \"often\" meant in the questions.",
    "Too long, I got bored near the end",
    "The page froze, so I had to reload it.\nHope my answers were saved.",
    "Good luck with your research :)",
    "I answered randomly on a few, sorry",
    "Very relevant to me; I've had a hard year.",
    "Caf\u00e9 noise in the background, so I may have been distracted",
    "Merci, tr\u00e8s int\u00e9ressant!",
    "Danke sch\u00f6n \u2013 gerne wieder.",
    "Is there a way to see my results?",
    "The scale went 1-7 but I wanted 8 for some, haha",
    "-",
    "."
  )
  n <- nrow(.data)
  txt <- sample(pool, n, replace = TRUE)
  txt[stats::runif(n) < p_empty] <- ""
  .data[[col]] <- txt
  .data
}
