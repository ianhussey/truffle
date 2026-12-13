dat_demo <- function(n = 20, seed = 1) {
  truffle_likert(n_per_condition = n, n_items = c(3, 4), n_levels = c(5, 7),
                 seed = seed) |>
    truffle_demographics()
}

test_that("dirt_categories adds inconsistent labels", {
  d <- dat_demo(50)
  out <- dirt_categories(d, prop = .3, synonyms = list(control = "ctrl"), seed = 1)
  expect_gt(length(unique(out$condition)), 2)
  changed <- out$condition != d$condition
  expect_equal(sum(changed), 30)
  # harmonising recovers the labels for space and case changes
  fixed <- tolower(trimws(out$condition))
  expect_true(all(fixed[!changed] == d$condition[!changed]))
  expect_type(truffle_key(out), "list")
  expect_error(dirt_categories(d, cols = "nope"), "not found")
  expect_equal(.typo("ab"), "abab")
})

test_that("dirt_value_labels writes text labels in order", {
  d <- dat_demo()
  out <- dirt_value_labels(d)
  expect_true(all(out$X1_item1 %in% .agreement_labels(5)))
  expect_true(all(out$X2_item1 %in% .agreement_labels(7)))
  back <- match(out$X2_item2, .agreement_labels(7))
  expect_equal(back, d$X2_item2)
  expect_equal(attr(out, "value_labels")$X1_item1, .agreement_labels(5))
  inc <- dirt_value_labels(d, p_inconsistent = .5, seed = 2)
  expect_true(any(!inc$X2_item1 %in% .agreement_labels(7)))
  expect_equal(.agreement_labels(10)[c(1, 10)], c("1 (Strongly disagree)",
                                                  "10 (Strongly agree)"))
  # impossible values stay as numbers
  iv <- dirt_impossible_values(d, prop = .3, cols = "X1_item1", seed = 3)
  lab <- dirt_value_labels(iv, cols = "X1_item1", labels = .agreement_labels(5))
  expect_true("99" %in% lab$X1_item1)
})

test_that("dirt_long reshapes items to long format", {
  d <- dat_demo(5)
  out <- dirt_long(d)
  expect_equal(nrow(out), nrow(d) * 7)
  expect_true(all(c("item", "response", "age", "condition") %in% names(out)))
  wide <- tidyr::pivot_wider(out, names_from = "item", values_from = "response")
  expect_equal(as.data.frame(wide)[names(d)], as.data.frame(d), ignore_attr = TRUE)
  expect_type(truffle_key(out), "list")
  sh <- dirt_long(d, shuffle = TRUE, seed = 1)
  expect_false(identical(sh$item, out$item))
})

test_that("dirt_split makes two tables with mismatched ids", {
  d <- dat_demo(50)
  parts <- dirt_split(d, p_messy_id = .1, p_only_first = .05,
                      p_only_second = .05, seed = 1)
  expect_named(parts, c("first", "second"))
  expect_false(any(c("age", "gender") %in% names(parts$first)))
  expect_equal(names(parts$second), c("id", "age", "gender"))
  expect_equal(nrow(parts$first), 95)
  expect_equal(nrow(parts$second), 95)
  clean_id <- as.integer(sub("^P", "", toupper(trimws(parts$second$id))))
  joined <- merge(parts$first, data.frame(parts$second[-1], id = clean_id),
                  by = "id")
  expect_equal(nrow(joined), 90)
  expect_equal(joined$age, d$age[match(joined$id, d$id)])
  un <- attr(parts, "unmatched")
  expect_length(un$only_first, 5)
  expect_error(dirt_split(d, id_col = "nope"), "not found")
})

test_that("dirt_free_text and dirt_pii add columns", {
  d <- dat_demo(30)
  ft <- dirt_free_text(d, p_empty = .3, seed = 1)
  expect_type(ft$comments, "character")
  expect_true(any(ft$comments == ""))
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  write_dirty(dirt_free_text(data.frame(id = 1:200), p_empty = 0, seed = 2), path)
  back <- utils::read.csv(path, encoding = "UTF-8")
  expect_equal(nrow(back), 200)

  p <- dirt_pii(d, fields = c("name", "email", "ip", "phone"), seed = 1)
  expect_equal(names(p)[1:5], c("id", "name", "email", "ip_address", "phone"))
  expect_true(all(grepl("@example\\.com$", p$email)))
  expect_true(all(grepl("^(192\\.0\\.2|198\\.51\\.100|203\\.0\\.113)\\.", p$ip_address)))
  expect_type(truffle_key(p), "list")
})

test_that("dirt_survey_export adds metadata, previews and extra header rows", {
  d <- dat_demo(10)
  e <- dirt_survey_export(d, preview_rows = 2, p_incomplete = .2, seed = 1)
  meta <- c("StartDate", "EndDate", "Status", "Progress", "Duration (in seconds)",
            "Finished", "RecordedDate", "ResponseId")
  expect_equal(names(e)[1:8], meta)
  expect_equal(nrow(e), 2 + 2 + 20)
  expect_equal(e$StartDate[1], "Start Date")
  expect_match(e$StartDate[2], "ImportId")
  info <- attr(e, "survey_export")
  expect_equal(info$preview_rows, 3:4)
  expect_true(all(e$Status[info$preview_rows] == "Survey Preview"))
  expect_true(all(e$Finished[info$incomplete_rows] == "FALSE"))
  expect_true(all(!is.na(e$condition[-(1:2)])))

  plain <- dirt_survey_export(d, header_rows = FALSE, preview_rows = 0,
                              p_incomplete = 0, seed = 1)
  expect_equal(nrow(plain), 20)
  expect_type(plain$Progress, "integer")
  expect_true(all(plain$Finished))
})
