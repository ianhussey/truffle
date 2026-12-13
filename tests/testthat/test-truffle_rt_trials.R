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
