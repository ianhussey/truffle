#' Check Generated Data
#'
#' Checks a dataset by computing, per scale, the sum-score Cohen's \emph{d}
#' between the two groups in \code{condition} (or eta squared with more than
#' two groups),
#' the correlation matrix among scale sum scores, Cronbach's alpha, and
#' item-level histograms (by condition where there is one).
#'
#' Scales and items are taken from the answer key that [truffle_likert()]
#' attaches (see [truffle_key()]), so custom item prefixes and reverse-keyed
#' items are handled correctly. If the data have no key (e.g., after
#' reading them from a file), scales are found from the column names with
#' \code{id_regex}; in that case reverse-keyed items must be reversed first.
#'
#' @param .data A data frame of item-level Likert data. If it has a
#'   \code{condition} column, that column must have two or more groups.
#'   Optional columns \code{id}, \code{age}, \code{gender} are ignored.
#' @param id_regex Regular expression with one capturing group for the scale
#'   label, used when \code{.data} has no answer key (default
#'   \code{"^(X\\d+)"}, matching \code{X1_item1}, \code{X2_item3}, ...).
#'
#' @return A list with:
#' \describe{
#'   \item{\code{cohens_d}}{Named numeric vector: Cohen's \emph{d} per scale
#'     sum score (group 2 minus group 1), or \code{NULL} without a
#'     \code{condition} column or with more than two groups.}
#'   \item{\code{eta_sq}}{With more than two groups: eta squared per scale
#'     from a one-way ANOVA; otherwise \code{NULL}.}
#'   \item{\code{r}}{Correlation matrix among scale sum scores.}
#'   \item{\code{alpha}}{Named numeric vector: Cronbach's alpha per scale.}
#'   \item{\code{item_histograms}}{A ggplot object with histograms faceted by
#'     item (and condition), or \code{NULL} (with a message) if the \pkg{ggplot2}
#'     package is not installed.}
#' }
#'
#' @examples
#' dat <- truffle_likert(
#'   n_items = c(4, 4),
#'   alpha = .80,
#'   factors = c("X1_latent", "X2_latent"),
#'   prefixes = c("X1_item", "X2_item"),
#'   approx_d_between_groups = 0.5,
#'   n_per_condition = 50,
#'   n_levels = 5,
#'   seed = 1
#' )
#' out <- truffle_check(dat)
#' out$cohens_d
#' out$r
#' out$alpha
#' if (requireNamespace("ggplot2", quietly = TRUE)) out$item_histograms
#'
#' # Cross-sectional data with custom scale names
#' cs <- truffle_likert(study_design = "crosssectional", n_items = c(4, 4),
#'                      prefixes = c("anxiety_item", "mood_item"),
#'                      n_per_condition = 100, seed = 1)
#' truffle_check(cs)$r
#'
#' @export
#' @importFrom tidyr pivot_longer
#' @importFrom stats na.omit cor
truffle_check <- function(.data, id_regex = "^(X\\d+)") {
  stopifnot(is.data.frame(.data))
  design <- attr(.data, "truffle_key", exact = TRUE)$design
  if (!is.null(design) && design %in% c("prepost", "rt_trials")) {
    stop("truffle_check() is for data from truffle_likert(); for '", design,
         "' data, see truffle_key(.data)$results.")
  }
  has_condition <- "condition" %in% names(.data)
  if (has_condition) {
    lv <- unique(as.character(stats::na.omit(.data$condition)))
    if (length(lv) < 2L) {
      stop("`condition` must have at least two non-missing levels.")
    }
    # keep the order used when generating, if known
    key <- attr(.data, "truffle_key", exact = TRUE)
    if (!is.null(key) && setequal(names(key$n), lv)) {
      lv <- names(key$n)
    } else if (is.factor(.data$condition)) {
      lv <- intersect(levels(.data$condition), lv)
    }
  }

  key <- attr(.data, "truffle_key", exact = TRUE)
  if (!is.null(key) && all(key$items$item %in% names(.data))) {
    items <- key$items
    n_levels <- stats::setNames(as.list(key$targets$n_levels), key$targets$scale)
  } else {
    cand <- setdiff(names(.data), c("id", "condition", "gender", "age"))
    cand <- grep(id_regex, cand, value = TRUE, perl = TRUE)
    if (length(cand) == 0L) {
      stop("No item columns match `id_regex` = ", id_regex, ".")
    }
    items <- data.frame(
      item = cand,
      scale = sub(paste0(id_regex, ".*"), "\\1", cand, perl = TRUE),
      reversed = FALSE,
      stringsAsFactors = FALSE
    )
    n_levels <- lapply(split(items$item, items$scale), function(cols) {
      max(unlist(lapply(.data[cols], function(v) {
        suppressWarnings(as.numeric(as.character(v)))
      })), na.rm = TRUE)
    })
  }

  res <- .truffle_results(
    .data,
    items = items,
    n_levels = n_levels,
    condition = if (has_condition) "condition" else NULL,
    condition_levels = if (has_condition) lv else NULL
  )

  cohens_d <- if (has_condition && length(lv) == 2L) {
    stats::setNames(round(res$results$d, 2), res$results$scale)
  } else {
    NULL
  }
  eta_sq <- if (has_condition && length(lv) > 2L) {
    stats::setNames(round(res$results$eta_sq, 3), res$results$scale)
  } else {
    NULL
  }
  alpha <- stats::setNames(round(res$results$alpha, 2), res$results$scale)

  item_histograms <- .item_histograms(.data, items, has_condition)

  list(
    cohens_d = cohens_d,
    eta_sq = eta_sq,
    r = round(res$r, 2),
    alpha = alpha,
    item_histograms = item_histograms
  )
}

# Histograms of the item responses (and by condition), if ggplot2 is installed
.item_histograms <- function(.data, items, has_condition) {
  if (!.has_ggplot2()) {
    message("Install the ggplot2 package to get `item_histograms`.")
    return(NULL)
  }
  long <- tidyr::pivot_longer(
    .data[c(if (has_condition) "condition", items$item)],
    cols = tidyselect::all_of(items$item),
    names_to = "item",
    values_to = "score",
    values_transform = list(score = function(v) suppressWarnings(as.numeric(as.character(v))))
  )
  item_histograms <- ggplot2::ggplot(long, ggplot2::aes(score)) +
    ggplot2::geom_histogram(binwidth = 1)
  item_histograms <- if (has_condition) {
    item_histograms + ggplot2::facet_wrap(item ~ condition)
  } else {
    item_histograms + ggplot2::facet_wrap(~item)
  }
  item_histograms
}

.has_ggplot2 <- function() requireNamespace("ggplot2", quietly = TRUE)
