test_that("truffle_check returns Cohen's d, a correlation matrix, and a ggplot", {
  d <- truffle_likert(
    n_per_condition = 40,
    n_items = c(4, 4),
    alpha = c(.7, .8),
    approx_d_between_groups = 0.5,
    n_levels = 5,
    seed = 42
  )
  out <- truffle_check(d)
  expect_named(out, c("cohens_d", "eta_sq", "r", "alpha", "item_histograms"))
  expect_length(out$cohens_d, 2)
  expect_true(is.matrix(out$r))
  expect_equal(dim(out$r), c(2, 2))
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_s3_class(out$item_histograms, "ggplot")
  }
})

test_that("truffle_check requires a condition column to have two levels", {
  d <- data.frame(id = 1:4, X1_item1 = 1:4, X1_item2 = c(1, 3, 2, 4))
  # no condition column: treated as cross-sectional
  expect_null(truffle_check(d)$cohens_d)

  d$condition <- c("a", "a", "a", "a")
  expect_error(truffle_check(d), "at least two")
})

test_that("truffle_check handles cross-sectional data and custom prefixes", {
  cs <- truffle_likert(study_design = "crosssectional", n_items = c(4, 4),
                       prefixes = c("anx_item", "mood_item"),
                       n_per_condition = 200, seed = 3)
  out <- truffle_check(cs)
  expect_null(out$cohens_d)
  expect_equal(names(out$alpha), c("anx", "mood"))
  expect_equal(dim(out$r), c(2, 2))
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_s3_class(out$item_histograms, "ggplot")
  }
})

test_that("truffle_check uses the key to undo reverse-keyed items", {
  d <- truffle_likert(n_per_condition = 300, n_items = 6, alpha = .8,
                      approx_d_between_groups = .6, reverse_items = 2, seed = 4)
  plain <- truffle_likert(n_per_condition = 300, n_items = 6, alpha = .8,
                          approx_d_between_groups = .6, seed = 4)
  expect_gt(truffle_check(d)$cohens_d[[1]], 0.3)
  # without the key, reversed items are scored the wrong way round
  d_nokey <- d
  attr(d_nokey, "truffle_key") <- NULL
  expect_lt(truffle_check(d_nokey)$alpha[[1]], truffle_check(d)$alpha[[1]])
})

test_that("truffle_check works without a key using id_regex", {
  d <- data.frame(id = 1:6, A_1 = c(1, 2, 3, 4, 5, 5), A_2 = c(1, 2, 3, 4, 4, 5))
  out <- truffle_check(d, id_regex = "^(A)_")
  expect_equal(names(out$alpha), "A")
  expect_error(truffle_check(d), "id_regex")
})

test_that("truffle_check works without ggplot2", {
  dat <- truffle_likert(n_per_condition = 20, n_items = 4, seed = 1)
  local_mocked_bindings(.has_ggplot2 = function() FALSE)
  expect_message(out <- truffle_check(dat), "ggplot2")
  expect_null(out$item_histograms)
  expect_length(out$cohens_d, 1)
})
