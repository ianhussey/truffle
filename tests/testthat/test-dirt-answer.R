test_that("dirt_careless writes careless patterns and logs them", {
  d <- truffle_likert(n_per_condition = 100, n_items = c(5, 5), n_levels = 7,
                      seed = 1)
  out <- dirt_careless(d, prop = 0.2, seed = 2)
  log <- attr(out, "careless")
  expect_equal(nrow(log), 40)
  items <- paste0(rep(c("X1_item", "X2_item"), each = 5), 1:5)
  for (j in seq_len(nrow(log))) {
    v <- unlist(out[log$row[j], items])
    expect_true(all(v %in% 1:7))
    if (log$type[j] %in% c("straightline", "midpoint")) {
      expect_equal(length(unique(v)), 1)
    }
    if (log$type[j] == "midpoint") expect_true(all(v == 4))
  }
  # other rows unchanged
  other <- setdiff(seq_len(nrow(d)), log$row)
  expect_equal(as.data.frame(out)[other, items], as.data.frame(d)[other, items],
               ignore_attr = TRUE)
  expect_type(truffle_key(out), "list")
})

test_that("careless responding concentrated in one condition biases d", {
  d <- truffle_likert(n_per_condition = 300, n_items = 6, alpha = .85,
                      approx_d_between_groups = .8, seed = 3)
  out <- dirt_careless(d, prop = .3, types = "midpoint",
                       by_condition = c(control = 0, treatment = 1), seed = 3)
  log <- attr(out, "careless")
  expect_true(all(out$condition[log$row] == "treatment"))
  expect_lt(truffle_check(out)$cohens_d, truffle_check(d)$cohens_d - .1)
  expect_error(dirt_careless(data.frame(X1 = 1:3), by_condition = c(a = 1)),
               "condition")
})

test_that("dirt_careless shortens completion times", {
  d <- truffle_likert(n_per_condition = 50, n_items = 4, seed = 4)
  d$completion_time <- 1000
  out <- dirt_careless(d, prop = .2, time_col = "completion_time", seed = 4)
  rows <- attr(out, "careless")$row
  expect_true(all(out$completion_time[rows] <= 400))
  expect_true(all(out$completion_time[-rows] == 1000))
})

test_that("dirt_checks adds attention and manipulation checks", {
  d <- truffle_likert(n_per_condition = 200, n_items = 6, alpha = .85,
                      approx_d_between_groups = .8, seed = 5) |>
    dirt_careless(prop = .25, types = "midpoint",
                  by_condition = c(control = 0, treatment = 1), seed = 5) |>
    dirt_checks(n_attention = 2, seed = 5)
  chk <- attr(d, "checks")
  expect_equal(chk$attention$column, c("attention_check_1", "attention_check_2"))
  expect_true(all(c("attention_check_1", "manipulation_check") %in% names(d)))
  # checks are placed among the items, not at the end
  expect_lt(match("attention_check_1", names(d)), match("X1_item6", names(d)))

  passed <- d$attention_check_1 == chk$attention$instructed[1] &
    d$attention_check_2 == chk$attention$instructed[2] &
    d$manipulation_check == d$condition
  expect_equal(!passed, chk$failed)
  careless <- attr(d, "careless")$row
  expect_gt(mean(chk$failed[careless]), .7)
  expect_lt(mean(chk$failed[-careless]), .2)
  # excluding failures moves d back towards the clean value
  expect_gt(truffle_check(d[passed, ])$cohens_d, truffle_check(d)$cohens_d)
  expect_type(truffle_key(d), "list")

  cs <- truffle_likert(study_design = "crosssectional", n_items = 4,
                       n_per_condition = 20, seed = 6) |>
    dirt_checks(seed = 1)
  expect_false("manipulation_check" %in% names(cs))
  expect_error(dirt_checks(data.frame(X1 = 1:3), manipulation = TRUE),
               "condition")
})

test_that("dirt_test_rows adds recognisable test rows", {
  d <- truffle_likert(n_per_condition = 10, n_items = 4, seed = 7)
  d$completion_time <- 500
  d$date <- "2025-03-10"
  out <- dirt_test_rows(d, n = 3, seed = 7)
  expect_equal(nrow(out), 23)
  expect_equal(attr(out, "test_rows"), 1:3)
  expect_equal(out$id[1:3], c(0, 999, 9999))
  expect_true(all(out$completion_time[1:3] <= 30))
  expect_true(all(as.Date(out$date[1:3]) < as.Date("2025-03-10")))
  for (i in 1:3) {
    expect_equal(length(unique(unlist(out[i, paste0("X1_item", 1:4)]))), 1)
  }
  r <- dirt_test_rows(d, n = 2, position = "random", seed = 8)
  expect_true(all(r$id[attr(r, "test_rows")] %in% c(0, 999)))
  ch <- dirt_test_rows(data.frame(id = c("a", "b"), X1 = 1:2), n = 1)
  expect_equal(ch$id[1], "test")
})

test_that("by_condition concentrates impossible values and duplicates", {
  d <- truffle_likert(n_per_condition = 200, n_items = 5, seed = 9)
  iv <- dirt_impossible_values(d, prop = .1, n_levels = 7,
                               by_condition = c(control = 0, treatment = 1),
                               seed = 9)
  bad <- rowSums(as.data.frame(iv)[paste0("X1_item", 1:5)] > 7 |
                   as.data.frame(iv)[paste0("X1_item", 1:5)] < 1) > 0
  expect_true(all(iv$condition[bad] == "treatment"))

  du <- dirt_duplicates(d, prop = .2, by_condition = c(control = 0, treatment = 1),
                        seed = 9)
  src <- attr(du, "duplicates")$source_row
  expect_true(all(d$condition[src] == "treatment"))
})
