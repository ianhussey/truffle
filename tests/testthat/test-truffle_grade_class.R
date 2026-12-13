make_class <- function() {
  truffle_exercise(n_per_condition = 20, seed = 1,
                   student_ids = c("anna", "ben", "chloe", "dan"))
}

restore_names <- function(ex) {
  d <- ex$dirty
  map <- dirt_log(ex)$name_map
  names(d) <- map$old[match(names(d), map$new)]
  d
}

test_that("truffle_grade_class gives one row and score per student", {
  exs <- make_class()
  subs <- list(anna = exs$anna$solution, ben = restore_names(exs$ben),
               chloe = data.frame(x = 1))
  g <- truffle_grade_class(subs, exs)
  expect_equal(g$student, c("anna", "ben", "chloe", "dan"))
  expect_equal(g$score[1], 100)
  expect_lt(g$score[2], 100)
  expect_gt(g$score[2], 0)
  expect_match(g$note[3], "id")
  expect_equal(g$note[4], "no submission")
  expect_true(is.na(g$score[4]))
  expect_s3_class(attr(g, "grades")$ben, "truffle_grade")
})

test_that("truffle_grade_class reads a folder and the instructor folder", {
  dir <- file.path(tempdir(), "truffle-grade-class")
  on.exit(unlink(dir, recursive = TRUE))
  exs <- truffle_exercise(n_per_condition = 20, seed = 2,
                          student_ids = c("anna", "ben", "al"),
                          dir = file.path(dir, "ex"))
  subs <- file.path(dir, "subs")
  dir.create(file.path(subs, "ben"), recursive = TRUE)
  utils::write.csv(exs$anna$solution, file.path(subs, "Anna_cleaned.csv"),
                   row.names = FALSE)
  utils::write.csv(exs$ben$solution, file.path(subs, "ben", "final.csv"),
                   row.names = FALSE)
  # "al" must not match "anna" or "final"
  g <- truffle_grade_class(subs, file.path(dir, "ex", "instructor"))
  g <- g[order(g$student), ]
  expect_equal(g$student, c("al", "anna", "ben"))
  expect_equal(g$note[1], "no submission")
  expect_equal(g$file[2:3], c("Anna_cleaned.csv", "final.csv"))
  expect_equal(g$score[2:3], c(100, 100))
})

test_that("truffle_grade_class reports several files and bad input", {
  dir <- file.path(tempdir(), "truffle-grade-class2")
  on.exit(unlink(dir, recursive = TRUE))
  dir.create(dir)
  exs <- make_class()
  utils::write.csv(exs$dan$solution, file.path(dir, "dan_v1.csv"), row.names = FALSE)
  utils::write.csv(exs$dan$solution, file.path(dir, "dan_v2.csv"), row.names = FALSE)
  g <- truffle_grade_class(dir, exs)
  expect_match(g$note[g$student == "dan"], "several files")
  expect_error(truffle_grade_class(list(exs$anna$solution), exs), "named list")
  expect_error(truffle_grade_class(dir, exs$anna), "student_ids")
  expect_error(truffle_grade_class(file.path(dir, "nope"), exs), "not found")
})
