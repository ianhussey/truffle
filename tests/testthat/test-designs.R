test_that("unequal group sizes and more than two conditions", {
  d <- truffle_likert(n_items = c(4, 5), n_per_condition = c(30, 40, 50),
                      condition_names = c("a", "b", "c"), seed = 1)
  expect_equal(as.vector(table(d$condition)[c("a", "b", "c")]), c(30, 40, 50))
  key <- truffle_key(d)
  expect_equal(unname(key$n), c(30L, 40L, 50L))
  expect_equal(dim(key$latent_means), c(2, 3))
  expect_equal(unname(key$latent_means[1, ]), c(0, .5, .5))
  expect_true(all(c("F", "df1", "df2", "p", "eta_sq", "mean_c") %in%
                    names(key$results)))
  expect_null(key$targets$approx_d)

  chk <- truffle_check(d)
  expect_null(chk$cohens_d)
  expect_length(chk$eta_sq, 2)

  two <- truffle_likert(n_items = 4, n_per_condition = c(20, 60), seed = 2)
  expect_equal(as.vector(table(two$condition)), c(20, 60))
  expect_equal(truffle_key(two)$results$df, 78)

  expect_error(truffle_likert(n_items = 4, n_per_condition = c(10, 10, 10)),
               "one per condition")
  expect_error(truffle_likert(n_items = 4, condition_names = c("a", "a")),
               "distinct")
})

test_that("latent_means as a vector or matrix", {
  d <- truffle_likert(n_items = c(4, 4), n_per_condition = 400,
                      condition_names = c("x", "y", "z"),
                      latent_means = c(0, 1, -1), seed = 3)
  res <- truffle_key(d)$results
  expect_gt(res$mean_y[1], res$mean_x[1])
  expect_lt(res$mean_z[1], res$mean_x[1])

  m <- rbind(c(0, 0.8), c(0, 0))
  d2 <- truffle_likert(n_items = c(4, 4), n_per_condition = 300,
                       latent_means = m, seed = 4)
  key <- truffle_key(d2)
  expect_equal(key$targets$approx_d, c(.8, 0))
  expect_error(truffle_likert(n_items = c(4, 4), latent_means = matrix(0, 3, 2)),
               "one row per scale")
})

test_that("p_null sets some effects to zero and records them", {
  d <- truffle_likert(n_items = rep(3, 10), n_per_condition = 20, p_null = .5,
                      seed = 5)
  ad <- truffle_key(d)$targets$approx_d
  expect_true(any(ad == 0) && any(ad == .5))
  none <- truffle_likert(n_items = rep(3, 4), n_per_condition = 20, p_null = 1,
                         seed = 5)
  expect_true(all(truffle_key(none)$targets$approx_d == 0))
  expect_error(truffle_likert(n_items = 3, p_null = 2), "p_null")
})

test_that("scale presets set structure, names and reverse keys", {
  p <- truffle_scale_presets()
  expect_true(all(c("scale", "n_items", "n_levels", "alpha", "reversed") %in% names(p)))
  d <- truffle_likert(scales = c("PHQ9", "RSES"), n_per_condition = 30, seed = 6)
  expect_true(all(paste0("PHQ9_item", 1:9) %in% names(d)))
  expect_true(all(paste0("RSES_item", 1:10) %in% names(d)))
  key <- truffle_key(d)
  expect_equal(key$targets$scale, c("PHQ9", "RSES"))
  expect_equal(key$targets$n_levels, c(4L, 4L))
  expect_equal(key$items$item[key$items$reversed],
               paste0("RSES_item", c(2, 5, 6, 8, 9)))
  expect_true(all(unlist(d[paste0("PHQ9_item", 1:9)]) %in% 1:4))
  # explicit arguments override the presets
  d2 <- truffle_likert(scales = "SWLS", n_items = 3, n_per_condition = 10, seed = 6)
  expect_equal(sum(grepl("^SWLS_item", names(d2))), 3)
  expect_error(truffle_likert(scales = "nope"), "Unknown")
  expect_error(truffle_likert(), "n_items")
})

test_that("truffle_demographics can make age a covariate", {
  d <- truffle_likert(n_items = c(5, 5), n_per_condition = 500, seed = 7) |>
    truffle_demographics(age_r = c(X1 = .5))
  cov <- truffle_key(d)$covariates
  expect_equal(cov$scale, "X1")
  expect_gt(cov$observed_r, .35)
  expect_true(all(d$age >= 18 & d$age <= 45))
  expect_error(truffle_demographics(d, age_r = c(X9 = .2)), "Unknown")
  expect_error(truffle_demographics(d, age_r = c(X1 = 1.2)), "correlations")

  # without a key, scales come from X-names
  raw <- as.data.frame(d)[c("id", paste0("X2_item", 1:5))]
  attr(raw, "truffle_key") <- NULL
  out <- truffle_demographics(raw, age_r = c(X2 = -.4))
  expect_lt(stats::cor(out$age, rowSums(raw[-1])), -.2)
})

test_that("existing seeds give the same data as truffle 0.2.0", {
  # The values depend on lavaan's simulation code, so they were recorded
  # with one lavaan version and are only checked with that version
  skip_on_cran()
  skip_if_not(packageVersion("lavaan") == "0.6.17",
              "seed snapshot was recorded with lavaan 0.6.17")
  a <- as.data.frame(truffle_likert(n_items = c(4, 3), seed = 9,
                                    approx_d_between_groups = c(.2, .7)))
  expect_equal(unname(unlist(a[c(1, 150), 3:9])),
               c(6L, 1L, 2L, 3L, 4L, 2L, 5L, 2L, 5L, 2L, 7L, 2L, 5L, 4L))
  b <- as.data.frame(truffle_likert(study_design = "crosssectional",
                                    n_items = c(4, 3), seed = 3))
  expect_equal(unname(unlist(b[c(1, 77), 2:8])),
               c(3L, 2L, 7L, 2L, 5L, 1L, 3L, 1L, 5L, 6L, 7L, 5L, 4L, 5L))
})
