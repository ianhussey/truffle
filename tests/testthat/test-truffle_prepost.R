test_that("truffle_prepost makes single-group and mixed designs", {
  pp <- truffle_prepost(n_per_condition = 300, n_items = 5,
                        condition_names = "all", d_time = 0.6, seed = 1)
  key <- truffle_key(pp)
  expect_identical(key$design, "prepost")
  expect_false("condition" %in% names(pp))
  expect_true(all(c("X1_item1_pre", "X1_item5_post") %in% names(pp)))
  expect_true(all(c("mean_change", "d_z", "t", "p") %in% names(key$results)))
  expect_gt(key$results$d_z, 0.2)
  expect_gt(key$results$r_prepost, 0.1)

  rct <- truffle_prepost(n_per_condition = 300, n_items = c(4, 4),
                         approx_d_change = c(0.8, 0), reverse_items = 1,
                         seed = 2)
  key <- truffle_key(rct)
  expect_equal(nrow(key$results), 2)
  expect_gt(key$results$d[1], 0.3)
  expect_lt(abs(key$results$d[2]), 0.25)
  expect_equal(sum(key$items$reversed), 4)
  # the same items are reversed at both time points
  rev <- key$items[key$items$reversed, ]
  expect_setequal(sub("_(pre|post)$", "", rev$item[rev$time == "pre"]),
                  sub("_(pre|post)$", "", rev$item[rev$time == "post"]))
  expect_equal(dim(key$latent_means), c(2, 4))

  three <- truffle_prepost(n_per_condition = 30, n_items = 3,
                           condition_names = c("a", "b", "c"),
                           time_names = c("t1", "t2"), seed = 3)
  key <- truffle_key(three)
  expect_true(all(c("F", "eta_sq", "alpha_t1") %in% names(key$results)))
  expect_true("X1_item1_t2" %in% names(three))

  expect_identical(truffle_prepost(n_per_condition = 20, n_items = 3, seed = 9),
                   truffle_prepost(n_per_condition = 20, n_items = 3, seed = 9))
  expect_error(truffle_prepost(n_items = 3, r_prepost = 1), "r_prepost")
  expect_error(truffle_check(rct), "truffle_key")
})

