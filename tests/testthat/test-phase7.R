test_that("response_shift creates floor and ceiling effects without using random numbers", {
  base <- truffle_likert(n_per_condition = 200, n_items = 4, n_levels = 5, seed = 1)
  low <- truffle_likert(n_per_condition = 200, n_items = 4, n_levels = 5, seed = 1,
                        response_shift = -1.5)
  high <- truffle_likert(n_per_condition = 200, n_items = 4, n_levels = 5, seed = 1,
                         response_shift = 1.5)
  expect_lt(mean(low$X1_item1), mean(base$X1_item1) - 1)
  expect_gt(mean(high$X1_item1), mean(base$X1_item1) + 1)
  expect_gt(mean(low$X1_item1 == 1), .4)
  expect_null(truffle_key(base)$targets$response_shift)
  expect_equal(truffle_key(low)$targets$response_shift, -1.5)
  # same seed, same random draws: shifting never lowers a response
  expect_true(all(low$X1_item1 <= base$X1_item1))
  expect_error(truffle_likert(n_items = c(3, 3), response_shift = c(1, 2, 3)),
               "response_shift")
})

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

test_that("truffle_grade handles pre-post data", {
  rct <- truffle_prepost(n_per_condition = 30, n_items = 3, seed = 4)
  g <- truffle_grade(rct, rct)
  expect_true(all(g$results$difference == 0 | is.na(g$results$difference)))
  expect_true("d" %in% g$results$statistic)
})

test_that("truffle_rt_trials gives trial-level data whose answer depends on exclusions", {
  rt <- truffle_rt_trials(n_participants = 30, n_trials = 50, seed = 1)
  key <- truffle_key(rt)
  expect_identical(names(rt), c("id", "trial", "condition", "rt", "correct"))
  expect_equal(nrow(rt), 30 * 100)
  expect_equal(as.vector(table(rt$condition)), c(1500, 1500))
  expect_identical(key$design, "rt_trials")
  expect_equal(nrow(key$results), 3)
  expect_true(all(rt$rt[key$outliers$row[key$outliers$type == "fast"]] < 150))
  expect_true(all(rt$rt[key$outliers$row[key$outliers$type == "slow"]] > 2500))
  clean <- key$results[3, ]
  expect_lt(abs(clean$effect_ms - mean(key$participants$true_effect)), 15)
  # outliers add noise: the cleaned effect is more precise
  expect_gt(abs(clean$t), abs(key$results$t[1]))
  expect_true(abs(mean(rt$correct) - 0.95) < 0.02)

  none <- truffle_rt_trials(n_participants = 5, n_trials = 10, p_error = 0,
                            p_fast = 0, p_slow = 0, seed = 2)
  expect_equal(nrow(truffle_key(none)$outliers), 0)
  expect_true(all(none$correct == 1))
  expect_error(truffle_rt_trials(p_fast = .6, p_slow = .6), "exceed")
  expect_error(truffle_check(none), "rt_trials")
})
