#' Compute Sum Scores by Scale
#'
#' This function computes participant-level sum scores for each scale and
#' appends them to the data. It can handle missingness and optional
#' prorating.
#'
#' Items and scales are taken from the answer key that the `truffle_`
#' generators attach (see [truffle_key()]), so custom item names are handled
#' and reverse-keyed items are reversed before summing. For pre-post data,
#' each time point gets its own sum score (e.g., `X1_pre_sum`). If the data
#' have no key (e.g., after reading them from a file), or `cols` is given,
#' scales are found from the column names with `id_regex` (e.g., `X1_item1`,
#' `X1_item2` belong to scale `X1`) and no items are reversed.
#'
#' @param .data A data.frame containing item-level data.
#' @param cols Optional character vector of item columns to score. By
#'   default, all items in the answer key, or all columns matching
#'   `id_regex` when there is no key.
#' @param id_regex A regular expression with a capturing group for the scale ID
#'   (default: "^(X\\d+)"). Used when there is no answer key or `cols` is
#'   given.
#' @param suffix A suffix for the resulting sum-score column names (default: "_sum").
#' @param na_rm Logical; ignore NAs when summing (default TRUE).
#' @param min_non_missing Integer; minimum answered items required per scale (default 1).
#' @param prorate Logical; if TRUE, prorate sums by k/answered (default TRUE).
#' @param add_counts Logical; if TRUE, also append counts of non-missing items per scale.
#' @param count_suffix Suffix for the count columns (default "_n").
#'
#' @details
#' This is a quick helper for instructors: it does not clean impossible
#' values, and it reverses items only when the answer key says so. To score data the way a student should (one scale
#' at a time, with cleaning, reverse-scoring and diagnostics), use
#' [snuffle_sum_scores()]. The two agree on complete, clean, correctly keyed
#' data.
#'
#' @seealso [snuffle_sum_scores()]
#' @importFrom utils head
#' @return A data.frame equal to `.data` with sum-score columns (and optionally
#'   count columns) appended at the end.
#' @examples
#' dat <- data.frame(
#'   id = 1:3,
#'   X1_item1 = c(1, 2, 3),
#'   X1_item2 = c(2, NA, 4),
#'   X2_item1 = c(5, 4, 3),
#'   X2_item2 = c(4, 4, 2)
#' )
#' truffle_sum_scores_by_scale(dat)
#'
#' # Without prorating, and with counts of answered items
#' truffle_sum_scores_by_scale(dat, prorate = FALSE, add_counts = TRUE)
#'
#' # With an answer key: custom item names and a reverse-keyed item
#' gen <- truffle_likert(n_per_condition = 20, n_items = c(3, 3),
#'                       prefixes = c("anx", "dep"), reverse_items = 1,
#'                       seed = 1)
#' head(truffle_sum_scores_by_scale(gen))
#' @export
truffle_sum_scores_by_scale <- function(
  .data,
  cols = NULL,
  id_regex = "^(X\\d+)", # captures scale IDs like X1, X2, ...
  suffix = "_sum",
  na_rm = TRUE,
  min_non_missing = 1,
  prorate = TRUE,
  add_counts = FALSE,
  count_suffix = "_n"
) {
  stopifnot(is.data.frame(.data))
  nms <- colnames(.data)
  key <- attr(.data, "truffle_key", exact = TRUE)
  use_key <- is.null(cols) && !is.null(key) && !is.null(key$items) &&
    all(key$items$item %in% nms)

  if (use_key) {
    # 1) Items, scales and reverse keying from the answer key
    it <- key$items
    ids <- if (!is.null(it$time)) paste0(it$scale, "_", it$time) else it$scale
    ids <- factor(ids, levels = unique(ids))
    idx <- split(match(it$item, nms), ids)
    n_lv <- stats::setNames(key$targets$n_levels, key$targets$scale)
    rev_max <- ifelse(it$reversed, n_lv[it$scale] + 1, NA_real_)
    names(rev_max) <- it$item
  } else {
    # 1) Keep only columns matching the regex and extract IDs (X1, X2, ...)
    if (!is.null(cols)) {
      bad <- setdiff(cols, nms)
      if (length(bad) > 0) {
        stop("Columns not found in `.data`: ", paste(bad, collapse = ", "))
      }
    }
    pool <- if (is.null(cols)) nms else cols
    nms_sel <- pool[grepl(id_regex, pool, perl = TRUE)]
    if (length(nms_sel) == 0L) {
      stop(
        "No columns match id_regex = ",
        id_regex,
        ". Example names: ",
        paste(head(pool, 5), collapse = ", ")
      )
    }
    ids <- sub(paste0(id_regex, ".*"), "\\1", nms_sel, perl = TRUE)
    # 2) Group indices by extracted IDs (many items -> one scale), ordering
    # X1, X2, ..., X10 numerically and other names by first appearance
    num <- suppressWarnings(as.integer(sub("^X(\\d+)$", "\\1", ids)))
    lv <- unique(ids)
    if (!anyNA(num)) lv <- lv[order(num[match(lv, ids)])]
    idx <- split(match(nms_sel, nms), factor(ids, levels = lv))
    rev_max <- NULL
  }

  # 3) Coercion helper
  to_num <- function(x) {
    if (is.ordered(x) || is.factor(x)) {
      return(as.integer(x))
    }
    if (is.character(x)) {
      return(suppressWarnings(as.numeric(x)))
    }
    as.numeric(x)
  }

  sums_list <- vector("list", length(idx))
  counts_list <- vector("list", length(idx))
  names(sums_list) <- names(counts_list) <- names(idx)

  # 4) Compute row-wise sums (with optional missingness handling)
  for (nm in names(idx)) {
    item_cols <- idx[[nm]]
    X <- as.data.frame(lapply(.data[, item_cols, drop = FALSE], to_num))
    if (!is.null(rev_max)) {
      for (j in seq_along(item_cols)) {
        m <- rev_max[[nms[item_cols[j]]]]
        if (!is.na(m)) X[[j]] <- m - X[[j]]
      }
    }
    k <- ncol(X)

    n_nonmiss <- rowSums(!is.na(X))
    s <- rowSums(X, na.rm = na_rm)

    s[n_nonmiss < min_non_missing] <- NA_real_

    if (prorate) {
      scale_factor <- ifelse(n_nonmiss > 0, k / n_nonmiss, NA_real_)
      s <- s * scale_factor
    }

    sums_list[[nm]] <- s
    counts_list[[nm]] <- n_nonmiss
  }

  # 5) Assemble
  sums <- as.data.frame(sums_list, check.names = FALSE)
  names(sums) <- paste0(names(sums), suffix)

  if (add_counts) {
    counts <- as.data.frame(counts_list, check.names = FALSE)
    names(counts) <- paste0(
      sub(paste0(suffix, "$"), "", names(sums)),
      count_suffix
    )
    new_cols <- dplyr::bind_cols(sums, counts)
  } else {
    new_cols <- sums
  }

  # 6) Append to original data (sum/count columns at the end)
  dplyr::bind_cols(.data, new_cols)
}
