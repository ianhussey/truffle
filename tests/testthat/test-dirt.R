items_df <- function(n = 20) {
  data.frame(
    id = seq_len(n),
    X1_item1 = sample(1:5, n, replace = TRUE),
    X1_item2 = sample(1:5, n, replace = TRUE)
  )
}

test_that("dirt_impossible_values injects the replacement value into X columns", {
  set.seed(1)
  df <- items_df(100)
  out <- dirt_impossible_values(df, prop = 0.5, replacement_value = 99L)
  expect_equal(dim(out), dim(df))
  expect_true(any(out$X1_item1 == 99 | out$X1_item2 == 99))
  # non-X columns are untouched
  expect_equal(out$id, df$id)
})

test_that("dirt_missingness introduces missing values", {
  set.seed(2)
  df <- items_df(100)
  out <- dirt_missingness(df, prop = 0.2, dirtier = FALSE)
  expect_equal(nrow(out), nrow(df))
  expect_true(anyNA(out))
})

test_that("dirt_duplicates appends duplicated rows", {
  df <- items_df(20)
  out <- dirt_duplicates(df, prop = 0.5)
  expect_gt(nrow(out), nrow(df))
  expect_equal(ncol(out), ncol(df))
})

test_that("dirt_duplicates with prop 0 returns the data unchanged", {
  df <- items_df(10)
  expect_equal(nrow(dirt_duplicates(df, prop = 0)), nrow(df))
})

test_that("dirt_numbers formats numeric columns as character with units", {
  df <- data.frame(rt = c(1234, 5678))
  out <- dirt_numbers(df, cols = "rt", unit = " ms")
  expect_type(out$rt, "character")
  expect_true(all(grepl(" ms$", out$rt)))
  expect_true(any(grepl(",", out$rt)))
})

test_that("dirt_dates appends a character date column with mixed formats", {
  df <- data.frame(id = 1:50)
  out <- dirt_dates(df, col = "date", seed = 1)
  expect_true("date" %in% names(out))
  expect_type(out$date, "character")
})

test_that("dirt_untidy appends a combined block/trial column", {
  df <- data.frame(id = 1:5)
  out <- dirt_untidy(df)
  expect_true("block_trial" %in% names(out))
  expect_true(all(grepl("^block\\d+_trial\\d{3}$", out$block_trial)))
})

test_that("dirt_colnames corrupts names and records a name_map", {
  df <- data.frame(id = 1:3, extroversion_sum = 1:3, reaction_time_ms = 1:3)
  out <- dirt_colnames(df, prop = 1, seed = 123)
  expect_equal(nrow(out), nrow(df))
  nm <- attr(out, "name_map")
  expect_s3_class(nm, "data.frame")
  expect_equal(nm$old, names(df))
})

test_that("dirt_header_rows prepends header lines to the CSV body", {
  df <- data.frame(id = 1:3, score = c(10, 20, 15))
  out <- dirt_header_rows(df, headers = c("line one", "line two"))
  expect_type(out, "character")
  expect_equal(out[1:2], c("line one", "line two"))
  # the original column header follows the prepended lines
  expect_match(out[3], "id")
})

# ---- refinements (0.2.0) ---------------------------------------------------

test_that("dirt_demographics dirties existing columns in place", {
  set.seed(10)
  clean <- truffle_demographics(data.frame(id = 1:200))
  messy <- dirt_demographics(clean, p_messy_age = 0, p_age_in_gender = 0,
                             p_fmt_misspell = 0, p_age_typo = 0,
                             p_birth_year = 0, seed = 1)
  # with no dirt, the clean values survive (as character)
  expect_equal(messy$age, as.character(clean$age))
  expect_equal(messy$gender, clean$gender)
  expect_equal(names(messy)[1:3], c("id", "age", "gender"))
})

test_that("dirt_demographics adds typos and birth years", {
  clean <- truffle_demographics(data.frame(id = 1:300), age_min = 18, age_max = 45)
  messy <- dirt_demographics(clean, p_messy_age = 0, p_age_typo = 0.3,
                             p_birth_year = 0.3, year = 2025, seed = 2)
  age <- suppressWarnings(as.integer(messy$age))
  expect_true(any(age >= 1900, na.rm = TRUE)) # birth years
  expect_true(any(age < 10 | (age > 99 & age < 1900), na.rm = TRUE)) # typos
  by <- which(age >= 1900)
  expect_true(all((2025 - age[by] - clean$age[by]) %in% 0:1))
})

test_that("dirt_demographics works without an id column", {
  out <- dirt_demographics(data.frame(x = 1:5), seed = 1)
  expect_equal(names(out)[1:2], c("age", "gender"))
  expect_equal(nrow(out), 5)
})

test_that("dirt_duplicates is reproducible and keeps exact behaviour", {
  df <- items_df(20)
  set.seed(3)
  a <- dirt_duplicates(df, prop = 0.25)
  b <- dirt_duplicates(df, prop = 0.25, seed = 3)
  expect_equal(as.data.frame(a), as.data.frame(b), ignore_attr = TRUE)
  expect_equal(nrow(a), 25)
  expect_true(all(attr(a, "duplicates")$type == "exact"))
})

test_that("dirt_duplicates adds near and partial duplicates with a log", {
  df <- items_df(40)
  out <- dirt_duplicates(df, prop = 0, prop_near = 0.25, prop_partial = 0.25,
                         seed = 4)
  log <- attr(out, "duplicates")
  expect_equal(nrow(out), 60)
  expect_setequal(unique(log$type), c("near", "partial"))
  # duplicates keep the id of their source row
  expect_equal(out$id[log$row], df$id[log$source_row])
  # near duplicates differ from their source; partials have missing answers
  near <- log[log$type == "near", ]
  for (i in seq_len(nrow(near))) {
    expect_false(isTRUE(all.equal(
      unlist(out[near$row[i], ]), unlist(df[near$source_row[i], ]),
      check.attributes = FALSE
    )))
  }
  part <- log[log$type == "partial", ]
  expect_true(all(is.na(out$X1_item2[part$row])))
  # values stay within the observed range
  expect_true(all(out$X1_item1 >= 1 & out$X1_item1 <= 5, na.rm = TRUE))
})

test_that("dirt_untidy merges existing columns", {
  df <- data.frame(id = 1:3, age = c(20, 31, 45), gender = c("f", "m", "f"),
                   x = 1:3)
  out <- dirt_untidy(df, cols = c("age", "gender"))
  expect_equal(names(out), c("id", "age_gender", "x"))
  expect_equal(out$age_gender, c("20/f", "31/m", "45/f"))
  out2 <- dirt_untidy(df, cols = c("gender", "age"), sep = "-", col = "ga",
                      remove = FALSE)
  expect_true(all(c("age", "gender", "ga") %in% names(out2)))
  expect_error(dirt_untidy(df, cols = "age"), "two or more")
  expect_error(dirt_untidy(df, cols = c("age", "nope")), "not found")
})

test_that("dirt_dates adds out-of-window, ambiguous and timezone-shifted dates", {
  df <- data.frame(id = 1:200)
  base <- dirt_dates(df, seed = 5)
  # new options off: identical to before
  expect_equal(base$date, dirt_dates(df, seed = 5, p_outside = 0)$date)

  out <- dirt_dates(df, seed = 5, p_na = 0, p_outside = 0.1,
                    p_ambiguous = 0.1, p_tz_shift = 0.1,
                    start = "2023-01-01", end = "2023-12-31")
  truth <- attr(out, "true_dates")
  expect_s3_class(truth, "Date")
  expect_equal(sum(truth < as.Date("2023-01-01") | truth > as.Date("2023-12-31")), 20)
  expect_true(sum(grepl("^\\d{2}/\\d{2}/\\d{4}$", out$date)) >= 20)
  tz <- grepl("T(2[23]|0[01]):", out$date) & grepl("[+-]\\d{2}:\\d{2}$", out$date)
  expect_true(sum(tz) >= 20)
})

test_that("dirt_numbers mixes formats, approximations and ranges", {
  df <- data.frame(rt = c(round(stats::rlnorm(98, 7, 0.4)), NA, 1500))
  out <- dirt_numbers(df, cols = "rt", p_mixed = 0.3, p_approx = 0.1,
                      p_range = 0.1, seed = 6)
  expect_type(out$rt, "character")
  expect_true(is.na(out$rt[99]))
  expect_true(any(grepl("approx|~|c\\. |\\?|about", out$rt)))
  expect_true(any(grepl("\\d(-| - | to )\\d", out$rt)))
  expect_true(sum(!grepl("^[0-9,]+ ms$", out$rt), na.rm = TRUE) >= 40)
  expect_error(dirt_numbers(df, "rt", p_mixed = 0.8, p_range = 0.5), "exceed")
})

test_that("dirt_missingness honours cols and col_pattern as a regex", {
  df <- data.frame(id = 1:50, a_1 = 1:50, b_1 = 1:50, a_2 = 1:50)
  out <- dirt_missingness(df, prop = 0.2, dirtier = FALSE, col_pattern = "_1$",
                          seed = 1)
  expect_true(anyNA(out$a_1) && anyNA(out$b_1))
  expect_false(anyNA(out$a_2))
  out2 <- dirt_missingness(df, prop = 0.2, cols = "a_2", seed = 1)
  expect_type(out2$a_2, "character")
  expect_type(out2$a_1, "integer")
})

test_that("dirt_missingness supports per-column pools", {
  df <- data.frame(age = 20:69, X1 = rep(1:5, 10))
  out <- dirt_missingness(df, prop = 0.4, cols = c("age", "X1"),
                          pool = list(age = "prefer not to say",
                                      .default = "-99"),
                          seed = 2)
  expect_equal(sum(out$age == "prefer not to say"), 20)
  expect_equal(sum(out$X1 == "-99"), 20)
})

test_that("dirt_missingness MNAR and MAR bias which cells go missing", {
  df <- data.frame(group = rep(c("a", "b"), each = 500),
                   X1 = rep(1:5, 200))
  mnar <- dirt_missingness(df, prop = 0.3, dirtier = FALSE,
                           mechanism = "MNAR", seed = 3)
  expect_lt(mean(mnar$X1, na.rm = TRUE), mean(df$X1))
  mar <- dirt_missingness(df, prop = 0.3, dirtier = FALSE, mechanism = "MAR",
                          mar_col = "group", seed = 3)
  miss <- tapply(is.na(mar$X1), mar$group, mean)
  expect_gt(miss[["b"]], miss[["a"]])
  expect_error(dirt_missingness(df, mechanism = "MAR"), "mar_col")
})

test_that("dirt_impossible_values supports cols, pools, n_levels and seed", {
  df <- items_df(200)
  a <- dirt_impossible_values(df, prop = 0.2, seed = 1)
  b <- dirt_impossible_values(df, prop = 0.2, seed = 1)
  expect_equal(a, b)

  pooled <- dirt_impossible_values(df, prop = 0.3, replacement_value = c(0, 99),
                                   seed = 2)
  expect_true(all(c(0, 99) %in% pooled$X1_item1))

  lv <- dirt_impossible_values(df, prop = 0.3, n_levels = 5, seed = 3)
  vals <- unique(c(lv$X1_item1, lv$X1_item2))
  expect_true(all(vals %in% c(0:6, 55)))
  expect_true(all(c(0, 6, 55) %in% vals))

  one <- dirt_impossible_values(df, prop = 0.5, cols = "X1_item2",
                                n_levels = c(X1_item2 = 5), seed = 4)
  expect_equal(one$X1_item1, df$X1_item1)
  expect_error(dirt_impossible_values(df, n_levels = c(X1_item2 = 5)),
               "no entry")
})

test_that("dirt_colnames platform and question styles", {
  df <- data.frame(id = 1:2, age = 1:2, X1_item1 = 1:2, X1_item2 = 1:2,
                   X2_item1 = 1:2, completion_time = 1:2)
  p <- dirt_colnames(df, style = "platform")
  expect_equal(names(p), c("id", "Q1", "Q2_1", "Q2_2", "Q3_1", "Q4"))
  expect_equal(attr(p, "name_map")$old, names(df))

  q <- dirt_colnames(df, style = "question", labels = c(age = "How old are you?"))
  expect_equal(names(q)[1:2], c("id", "How old are you?"))
  expect_match(names(q)[3], "^X1 item 1\\. How much")
  expect_equal(names(q)[6], "Time taken to complete the survey")
})

test_that("write_dirty writes delimiters, decimal marks, encodings and extras", {
  dat <- data.frame(id = 1:2, name = c("Zoë", "Ann"), rt = c(1.5, NA))
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))

  write_dirty(dat, path, delim = ";", decimal_mark = ",", na = "-99",
              encoding = "latin1", headers = "note", footers = "end",
              eol = "\r\n")
  raw <- readBin(path, "raw", file.size(path))
  expect_true(any(raw == as.raw(0xeb))) # latin1 e-umlaut
  expect_true(any(raw == as.raw(0x0d))) # CR of CRLF
  lines <- readLines(path, warn = FALSE)
  expect_equal(lines[c(1, 2, 4, 5)],
               c("note", "\"id\";\"name\";\"rt\"", "2;\"Ann\";-99", "end"))
  expect_match(lines[3], ";1,5$", useBytes = TRUE)

  write_dirty(dirt_header_rows(dat, headers = "h"), path, bom = TRUE)
  raw <- readBin(path, "raw", 3)
  expect_equal(raw, as.raw(c(0xef, 0xbb, 0xbf)))
  expect_error(write_dirty(dat, path, delim = ",", decimal_mark = ","), "differ")
})

test_that("dirt_colnames never adds a unit to a column name", {
  dat <- data.frame(id = 1:5, age = 20:24, gender = "female",
                    X1_item1 = 1:5, X1_item2 = 1:5)
  nms <- unlist(lapply(1:60, function(s) names(dirt_colnames(dat, prop = 1, seed = s))))
  expect_false(any(grepl("(ms)", nms, fixed = TRUE)))
})
