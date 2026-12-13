test_that("truffle_sum_scores_by_scale appends one sum column per scale", {
  df <- data.frame(
    id = 1:3,
    X1_item1 = c(1, 2, 3),
    X1_item2 = c(4, 5, 6),
    X2_item1 = c(1, 1, 1),
    X2_item2 = c(2, 2, 2)
  )
  out <- truffle_sum_scores_by_scale(df)
  expect_true(all(c("X1_sum", "X2_sum") %in% names(out)))
  # X2 sum = 1 + 2 = 3 for every row
  expect_equal(out$X2_sum, c(3, 3, 3))
})

test_that("truffle_sum_scores_by_scale prorates over missing items", {
  df <- data.frame(
    X1_item1 = c(2, NA),
    X1_item2 = c(4, 4)
  )
  out <- truffle_sum_scores_by_scale(df, prorate = TRUE)
  # row 1: 2 + 4 = 6; row 2: only one item (4), prorated to 4 * 2 / 1 = 8
  expect_equal(out$X1_sum, c(6, 8))
})

test_that("truffle_sum_scores_by_scale can append non-missing counts", {
  df <- data.frame(X1_item1 = c(1, NA), X1_item2 = c(2, 2))
  out <- truffle_sum_scores_by_scale(df, add_counts = TRUE)
  expect_true("X1_n" %in% names(out))
  expect_equal(out$X1_n, c(2, 1))
})

test_that("truffle_sum_scores_by_scale errors when no columns match", {
  expect_error(
    truffle_sum_scores_by_scale(data.frame(a = 1, b = 2)),
    "No columns match"
  )
})

test_that("truffle_sum_scores_by_scale orders X10 after X2", {
  df <- data.frame(X10_item1 = 1, X2_item1 = 2, X1_item1 = 3)
  out <- truffle_sum_scores_by_scale(df)
  expect_equal(names(out)[4:6], c("X1_sum", "X2_sum", "X10_sum"))
})

test_that("truffle_sum_scores_by_scale only scores `cols` when given", {
  df <- data.frame(X1_item1 = 1:2, X1_item2 = 3:4, X2_item1 = 5:6)
  out <- truffle_sum_scores_by_scale(df, cols = c("X1_item1", "X1_item2"))
  expect_equal(setdiff(names(out), names(df)), "X1_sum")
  expect_equal(out$X1_sum, c(4, 6))
  expect_error(truffle_sum_scores_by_scale(df, cols = "nope"), "not found")
})

test_that("truffle_sum_scores_by_scale uses the answer key", {
  dat <- truffle_likert(n_per_condition = 30, n_items = c(4, 3),
                        prefixes = c("anx", "dep"), reverse_items = 1,
                        seed = 1)
  out <- truffle_sum_scores_by_scale(dat)
  expect_equal(setdiff(names(out), names(dat)), c("anx_sum", "dep_sum"))
  key <- truffle_key(dat)
  rev_item <- key$items$item[key$items$scale == "anx" & key$items$reversed]
  X <- as.data.frame(lapply(dat[key$items$item[key$items$scale == "anx"]],
                            function(v) as.numeric(as.character(v))))
  X[[rev_item]] <- 8 - X[[rev_item]]
  expect_equal(out$anx_sum, rowSums(X))
  # `cols` turns the key off: nothing is reversed
  plain <- truffle_sum_scores_by_scale(dat, cols = key$items$item,
                                       id_regex = "^([a-z]+)")
  expect_false(isTRUE(all.equal(plain$anx_sum, out$anx_sum)))
})

test_that("truffle_sum_scores_by_scale scores each time point of pre-post data", {
  dat <- truffle_prepost(n_per_condition = 10, n_items = 3, seed = 1)
  out <- truffle_sum_scores_by_scale(dat)
  expect_equal(setdiff(names(out), names(dat)), c("X1_pre_sum", "X1_post_sum"))
})
