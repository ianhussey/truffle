test_that("gender codings and generated typos vary between datasets", {
  d <- truffle_likert(n_per_condition = 100, n_items = 3, seed = 1) |>
    truffle_demographics()
  w <- dirt_demographics(d, p_fmt_misspell = 0, p_age_in_gender = 0, seed = 1)
  expect_equal(w$gender, d$gender)
  l <- dirt_demographics(d, gender_coding = "letters", p_fmt_misspell = 0,
                         p_age_in_gender = 0, seed = 1)
  expect_true(all(l$gender %in% c("M", "F", "X")))
  num <- dirt_demographics(d, gender_coding = "numbers", p_fmt_misspell = 0,
                           p_age_in_gender = 0, seed = 1)
  codes <- attr(num, "demographics")$gender_codes
  expect_equal(unname(codes[d$gender]), num$gender)
  ger <- dirt_demographics(d, gender_coding = "german", p_fmt_misspell = 0,
                           p_age_in_gender = 0, seed = 1)
  expect_true("weiblich" %in% ger$gender)

  codings <- vapply(1:12, function(s) {
    attr(dirt_demographics(d, gender_coding = "random", seed = s),
         "demographics")$gender_coding
  }, character(1))
  expect_gt(length(unique(codings)), 1)

  g1 <- dirt_demographics(d, typos = "generated", p_fmt_misspell = .5, seed = 1)
  g2 <- dirt_demographics(d, typos = "generated", p_fmt_misspell = .5, seed = 2)
  fixed_pool <- unique(unlist(lapply(c("male", "female", "nonbinary"), function(g) {
    vapply(1:200, function(i) .tweak_gender(g), character(1))
  })))
  v1 <- setdiff(unique(g1$gender), c(d$gender, 18:45))
  v2 <- setdiff(unique(g2$gender), c(d$gender, 18:45))
  expect_false(setequal(v1, v2))
  expect_true(any(!v1 %in% fixed_pool))
})

test_that("random missing codes differ between datasets and are recorded", {
  d <- data.frame(X1 = 1:100, X2 = 1:100)
  a <- dirt_missingness(d, prop = .2, pool = "random", seed = 1)
  b <- dirt_missingness(d, prop = .2, pool = "random", seed = 3)
  ca <- attr(a, "missing_codes")
  expect_true(length(ca) >= 2 && length(ca) <= 4)
  expect_false(identical(ca, attr(b, "missing_codes")))
  vals <- setdiff(unique(c(a$X1, a$X2)), as.character(1:100))
  expect_true(all(stats::na.omit(vals) %in% ca))
})

test_that("date formats, untidy patterns, header rows and impossible values vary", {
  df <- data.frame(id = 1:100, X1 = sample(1:5, 100, TRUE))
  dd <- dirt_dates(df, n_formats = 2, seed = 1)
  expect_length(attr(dd, "date_formats"), 2)
  expect_error(dirt_dates(df, n_formats = 20), "n_formats")
  expect_equal(dirt_dates(df, seed = 1)$date, dirt_dates(df, seed = 1)$date)

  pats <- vapply(1:10, function(s) attr(dirt_untidy(df, pattern = "random", seed = s),
                                        "untidy_pattern"), character(1))
  expect_gt(length(unique(pats)), 2)
  u <- dirt_untidy(df, pattern = "t%2$d-b%1$d", seed = 1)
  expect_match(u$block_trial[3], "^t3-b\\d$")

  h <- dirt_header_rows(df, headers = "random", seed = 1)
  n_h <- attr(h, "header_lines")
  expect_true(n_h >= 1 && n_h <= 4)
  expect_match(h[n_h + 1], "id")

  iv <- dirt_impossible_values(df, prop = .3, replacement_value = "random",
                               n_levels = 5, seed = 2)
  kinds <- attr(iv, "impossible_kinds")
  expect_true(length(kinds) %in% 2:3)
  expect_true(any(!iv$X1 %in% 1:5))
})

test_that("dirt_log collects the records", {
  d <- truffle_likert(n_per_condition = 20, n_items = 4, seed = 1) |>
    truffle_demographics() |>
    dirt_demographics(seed = 1) |>
    dirt_missingness(pool = "random", seed = 1) |>
    dirt_careless(prop = .1, seed = 1) |>
    dirt_duplicates(prop = .1, seed = 1) |>
    dirt_colnames(seed = 1)
  log <- dirt_log(d)
  expect_true(all(c("name_map", "duplicates", "careless", "demographics",
                    "missing_codes") %in% names(log)))
  expect_equal(dirt_log(data.frame(a = 1)), stats::setNames(list(), character(0)))
})
