test_that("truffle_likert attaches an answer key", {
  d <- truffle_likert(n_per_condition = 60, n_items = c(4, 5), alpha = c(.7, .8),
                      approx_d_between_groups = c(.3, .6), n_levels = c(5, 7),
                      seed = 1)
  key <- truffle_key(d)
  expect_named(key, c("design", "n", "targets", "target_r", "items",
                      "results", "r", "seed", "versions", "latent_means"))
  expect_equal(key$design, "factorial_between2")
  expect_equal(unname(key$n), c(60L, 60L))
  expect_equal(key$targets$scale, c("X1", "X2"))
  expect_equal(key$targets$approx_d, c(.3, .6))
  expect_equal(key$targets$n_levels, c(5L, 7L))
  expect_equal(nrow(key$items), 9)
  expect_false(any(key$items$reversed))
  expect_equal(key$seed, 1)
  expect_true(all(c("mean_control", "sd_treatment", "d", "d_ci_lower", "t",
                    "df", "p", "alpha") %in% names(key$results)))
  expect_equal(key$results$df, c(118, 118))
})

test_that("the key's results match a direct analysis", {
  d <- truffle_likert(n_per_condition = 80, n_items = 5, seed = 2)
  key <- truffle_key(d)
  s <- rowSums(d[paste0("X1_item", 1:5)])
  tt <- t.test(s[d$condition == "treatment"], s[d$condition == "control"],
               var.equal = TRUE)
  expect_equal(key$results$t, unname(tt$statistic))
  expect_equal(key$results$p, tt$p.value)
  expect_equal(key$results$mean_control, mean(s[d$condition == "control"]))
  expect_lt(key$results$d_ci_lower, key$results$d)
  expect_gt(key$results$d_ci_upper, key$results$d)
})

test_that("reverse_items reverse-keys items and records them", {
  base <- truffle_likert(n_per_condition = 30, n_items = c(5, 5), seed = 3)
  rev <- truffle_likert(n_per_condition = 30, n_items = c(5, 5), seed = 3,
                        reverse_items = c("X1_item2", "X2_item5"))
  expect_equal(rev$X1_item2, 8L - base$X1_item2)
  expect_equal(rev$X1_item1, base$X1_item1)
  key <- truffle_key(rev)
  expect_equal(key$items$item[key$items$reversed], c("X1_item2", "X2_item5"))
  # results are computed on correctly keyed scores
  expect_equal(key$results$t, truffle_key(base)$results$t)

  k <- truffle_likert(n_per_condition = 30, n_items = c(5, 4), seed = 3,
                      reverse_items = 2)
  expect_equal(as.vector(table(truffle_key(k)$items$scale[truffle_key(k)$items$reversed])),
               c(2, 2))
  expect_error(truffle_likert(n_items = 3, reverse_items = 3), "smaller")
  expect_error(truffle_likert(n_items = 3, reverse_items = "nope"), "Unknown")
})

test_that("the key survives truffle_ and dirt_ pipes and cross-sectional data", {
  d <- truffle_likert(n_per_condition = 20, n_items = 4, seed = 4) |>
    truffle_demographics() |>
    dirt_demographics(seed = 1) |>
    dplyr::mutate(x = 1)
  expect_type(truffle_key(d), "list")

  cs <- truffle_likert(study_design = "crosssectional", n_items = c(4, 4),
                       r_among_outcomes = .4, n_per_condition = 50, seed = 5)
  key <- truffle_key(cs)
  expect_equal(key$design, "crosssectional")
  expect_null(key$targets$approx_d)
  expect_true(all(c("mean", "sd", "alpha") %in% names(key$results)))
  expect_equal(unname(key$target_r[1, 2]), .4)

  lst <- truffle_likert(n_items = 4, return_continuous = TRUE, seed = 6)
  expect_type(truffle_key(lst), "list")
  expect_error(truffle_key(data.frame(a = 1)), "No answer key")
})

test_that("generated data recover the target alpha, d and r", {
  skip_on_cran()
  # large samples so sampling error is small; d and r are attenuated by
  # measurement error and discretisation, so the bounds are generous
  for (s in 1:3) {
    d <- truffle_likert(n_per_condition = 1500, n_items = c(6, 6),
                        alpha = c(.7, .85), r_among_outcomes = .5,
                        approx_d_between_groups = .5, n_levels = 7, seed = s)
    key <- truffle_key(d)
    expect_equal(key$results$alpha, c(.7, .85), tolerance = .05)
    expect_true(all(key$results$d > .5 * sqrt(c(.7, .85)) - .1))
    expect_true(all(key$results$d < .5 + .1))
    expect_gt(key$r[1, 2], .5 * sqrt(.7 * .85) - .1)
    expect_lt(key$r[1, 2], .5 + .1)
  }
})

test_that("the key records the versions that generated the data", {
  v <- truffle_key(truffle_likert(n_per_condition = 10, n_items = 3, seed = 1))$versions
  expect_named(v, c("R", "truffle", "lavaan"))
  expect_identical(v[["lavaan"]], as.character(packageVersion("lavaan")))
  expect_named(truffle_key(truffle_prepost(n_per_condition = 10, n_items = 3,
                                           seed = 1))$versions,
               c("R", "truffle", "lavaan"))
  expect_named(truffle_key(truffle_rt_trials(n_participants = 3, n_trials = 4,
                                             seed = 1))$versions,
               c("R", "truffle", "lavaan"))
})
