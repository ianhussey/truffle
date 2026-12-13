make_clean <- function(seed = 1) {
  truffle_likert(n_per_condition = 40, n_items = c(5, 4), seed = seed) |>
    truffle_demographics()
}

test_that("dirt_preset works at every difficulty and is reproducible", {
  dat <- make_clean()
  for (lv in c("easy", "medium", "hard")) {
    a <- dirt_preset(dat, lv, seed = 2)
    b <- dirt_preset(dat, lv, seed = 2)
    expect_identical(a, b)
    expect_identical(attr(a, "dirt_preset"), lv)
    expect_true(nrow(a) > nrow(dat))
    expect_true("name_map" %in% names(dirt_log(a)))
  }
  expect_true("careless" %in% names(dirt_log(dirt_preset(dat, "medium", seed = 2))))
  expect_false("careless" %in% names(dirt_log(dirt_preset(dat, "easy", seed = 2))))
})

test_that("the preset solution excludes the right rows and keeps the key", {
  dat <- make_clean()
  messy <- dirt_preset(dat, "hard", seed = 3)
  sol <- attr(messy, "solution")
  expect_false(is.null(attr(sol, "truffle_key")))
  ex_ids <- attr(sol, "excluded_ids")
  expect_true(length(ex_ids) > 0)
  expect_setequal(c(sol$id, ex_ids), dat$id)
  expect_false(any(grepl("check", names(sol))))
  # values that were not made unrecoverable equal the clean data
  m <- match(sol$id, dat$id)
  for (cc in truffle_key(dat)$items$item) {
    keep <- !is.na(sol[[cc]])
    expect_equal(sol[[cc]][keep], dat[[cc]][m][keep])
  }
  # most values survive
  expect_gt(mean(!is.na(sol$X1_item1)), 0.8)
})

test_that("truffle_grade gives a clean report for the solution", {
  ex <- truffle_exercise(n_per_condition = 30, difficulty = "medium", seed = 4)
  g <- truffle_grade(ex$solution, ex)
  expect_s3_class(g, "truffle_grade")
  expect_length(g$rows$missing_ids, 0)
  expect_length(g$rows$extra_ids, 0)
  expect_length(g$columns$missing, 0)
  expect_true(all(g$cells$wrong == 0))
  expect_true(all(abs(g$results$difference) < 1e-8 | is.na(g$results$difference)))
  expect_output(print(g), "all correct")
})

test_that("truffle_grade finds errors", {
  ex <- truffle_exercise(n_per_condition = 30, difficulty = "easy", seed = 5)
  sub <- ex$solution
  sub <- rbind(sub, sub[1, ])          # a duplicate
  sub <- sub[-2, ]                     # a wrongly dropped participant
  sub$age[3] <- 99                     # a wrong value
  sub$age[4] <- NA                     # set to NA
  sub$gender <- toupper(sub$gender)    # case is ignored
  sub$X1_item1 <- as.character(sub$X1_item1) # type is ignored
  sub$extra <- 1
  sub$condition <- NULL
  g <- truffle_grade(sub, ex)
  expect_identical(g$rows$missing_ids, as.character(ex$solution$id[2]))
  expect_identical(g$rows$duplicated_ids, as.character(ex$solution$id[1]))
  expect_identical(g$columns$missing, "condition")
  expect_identical(g$columns$extra, "extra")
  age <- g$cells[g$cells$column == "age", ]
  expect_equal(age$wrong, 1)
  expect_equal(age$set_na, 1)
  expect_equal(g$cells$wrong[g$cells$column == "gender"], 0)
  expect_equal(g$cells$wrong[g$cells$column == "X1_item1"], 0)
  expect_error(truffle_grade(sub[-1], ex), "no `id` column")
})

test_that("truffle_exercise is reproducible, varied, and per student", {
  a <- truffle_exercise(n_per_condition = 30, seed = 7)
  b <- truffle_exercise(n_per_condition = 30, seed = 7)
  expect_identical(a$dirty, b$dirty)
  expect_identical(a$brief, b$brief)
  expect_s3_class(a, "truffle_exercise")
  expect_output(print(a), "truffle exercise")
  designs <- vapply(1:6, function(s) {
    k <- truffle_exercise(n_per_condition = 20, seed = s)$key
    paste(nrow(k$targets), sum(k$targets$n_items), k$targets$n_levels[1])
  }, "")
  expect_gt(length(unique(designs)), 1)

  fixed <- truffle_exercise(n_per_condition = 20, randomize = FALSE, seed = 1)
  expect_equal(fixed$key$targets$n_items, 5)
  expect_equal(names(fixed$key$n), c("control", "treatment"))

  exs <- truffle_exercise(n_per_condition = 20, seed = 1,
                          student_ids = c("anna", "ben"))
  expect_named(exs, c("anna", "ben"))
  expect_false(identical(exs$anna$dirty, exs$ben$dirty))
  again <- truffle_exercise(n_per_condition = 20, seed = exs$ben$seed)
  expect_identical(again$dirty, exs$ben$dirty)
  expect_error(truffle_exercise(student_ids = c("a", "a")), "unique")

  preset <- truffle_exercise(n_per_condition = 20, seed = 1, scales = "PHQ9")
  expect_true(all(grepl("^PHQ9_item", preset$key$items$item)))
})

test_that("truffle_exercise writes the student's files and the solution", {
  dir <- file.path(tempdir(), "truffle-exercise-test")
  on.exit(unlink(dir, recursive = TRUE))
  ex <- truffle_exercise(n_per_condition = 20, difficulty = "hard", seed = 2,
                         dir = dir)
  expect_true(all(file.exists(ex$files)))
  expect_setequal(list.files(dir, recursive = TRUE),
                  c("student/brief.md", "student/codebook.csv", "student/data.csv",
                    "instructor/solution.csv", "instructor/key.rds",
                    "instructor/exercise.rds"))
  first <- readLines(file.path(dir, "student", "data.csv"),
                     n = length(ex$file_format$headers) + 1, encoding = "latin1")
  expect_true(grepl(";", first[length(first)]))
  expect_identical(readRDS(file.path(dir, "instructor", "key.rds")), ex$key)
  expect_identical(readLines(file.path(dir, "student", "brief.md")), ex$brief)
  expect_equal(readRDS(file.path(dir, "instructor", "exercise.rds"))$solution,
               ex$solution)
})

test_that("truffle_grade handles pre-post data", {
  rct <- truffle_prepost(n_per_condition = 30, n_items = 3, seed = 4)
  g <- truffle_grade(rct, rct)
  expect_true(all(g$results$difference == 0 | is.na(g$results$difference)))
  expect_true("d" %in% g$results$statistic)
})


test_that("truffle_exercise makes exercises for every design", {
  for (des in c("crosssectional", "prepost", "rt")) {
    for (lv in c("easy", "hard")) {
      ex <- truffle_exercise(des, n_per_condition = 20, difficulty = lv,
                             seed = 5)
      expect_s3_class(ex, "truffle_exercise")
      expect_equal(ex$design, des)
      expect_gt(nrow(ex$dirty), nrow(ex$solution) - 1)
      expect_true(all(ex$codebook$variable %in% names(ex$solution) |
                        grepl("check", ex$codebook$variable)))
      g <- truffle_grade(ex$solution, ex)
      expect_equal(sum(g$cells$wrong), 0)
      expect_length(g$rows$missing_ids, 0)
      expect_false(is.null(g$results))
      expect_true(all(abs(g$results$difference) < 1e-8))
    }
  }
})

test_that("the default between-subjects design is unchanged by `design`", {
  expect_identical(truffle_exercise(n_per_condition = 20, seed = 3)$dirty,
                   truffle_exercise("between", n_per_condition = 20,
                                    seed = 3)$dirty)
})

test_that("cross-sectional exercises have no conditions and grade correlations", {
  ex <- truffle_exercise("crosssectional", n_per_condition = 60, seed = 2)
  expect_false("condition" %in% names(ex$solution))
  expect_false(any(grepl("condition", ex$brief)))
  expect_true(any(grepl("correlations", ex$brief)))
  expect_true(any(grepl("^r_", truffle_grade(ex$solution, ex)$results$statistic)))
})

test_that("pre-post exercises describe both time points", {
  ex <- truffle_exercise("prepost", n_per_condition = 20, seed = 2)
  expect_true(any(grepl("_pre$", names(ex$solution))))
  expect_true(any(grepl("_post$", names(ex$solution))))
  expect_true(any(grepl("pre-test", ex$codebook$description)))
  expect_true(any(grepl("before \\(pre\\)", ex$brief)))
})

test_that("reaction-time exercises are graded by id and trial", {
  ex <- truffle_exercise("rt", n_per_condition = 15, difficulty = "hard",
                         seed = 4)
  sol <- ex$solution
  expect_equal(nrow(sol), 15 * 2 * truffle_key(sol)$targets$n_trials)
  expect_false("age" %in% names(sol))
  # dirty data: rt as text, duplicated trials, a pilot participant
  map <- dirt_log(ex)$name_map
  dirty <- ex$dirty
  names(dirty) <- map$old[match(names(dirty), map$new)]
  expect_type(dirty$rt, "character")
  g <- truffle_grade(dirty, ex)
  expect_gt(length(g$rows$duplicated_ids), 0)
  expect_true(any(grepl("^999/", g$rows$extra_ids)))
  expect_gt(sum(g$cells$wrong), 0)
  # a submission missing trials is reported by id/trial
  g2 <- truffle_grade(sol[-1, ], ex)
  expect_equal(g2$rows$missing_ids, paste0(sol$id[1], "/", sol$trial[1]))
  expect_equal(g2$results$statistic,
               c("n_participants", "effect_ms", "d_z", "t", "p"))
})

test_that("truffle_exercise without a seed leaves the random state alone", {
  set.seed(10)
  truffle_exercise(n_per_condition = 10)
  after_ex <- stats::runif(1)
  set.seed(10)
  sample.int(1e6, 1)
  expect_identical(after_ex, stats::runif(1))
  # and two calls without a seed give different exercises
  set.seed(1)
  a <- truffle_exercise(n_per_condition = 10)
  b <- truffle_exercise(n_per_condition = 10)
  expect_false(identical(a$seed, b$seed))
})

test_that("nothing given to students carries the answers", {
  ex <- truffle_exercise(n_per_condition = 20, difficulty = "hard", seed = 3)
  expect_setequal(names(attributes(ex$dirty)), c("names", "row.names", "class"))
  expect_true(all(c("name_map", "careless", "checks", "duplicates") %in%
                    names(dirt_log(ex))))
  expect_false(any(grepl("seed", ex$brief, ignore.case = TRUE)))
})

test_that("student_ids keeps student and instructor folders apart", {
  dir <- file.path(tempdir(), "truffle-class-test")
  on.exit(unlink(dir, recursive = TRUE))
  exs <- truffle_exercise(n_per_condition = 15, seed = 1,
                          student_ids = c("anna", "ben"), dir = dir)
  files <- list.files(dir, recursive = TRUE)
  expect_setequal(files[startsWith(files, "student/")],
                  paste0("student/", rep(c("anna", "ben"), each = 3), "/",
                         c("brief.md", "codebook.csv", "data.csv")))
  expect_true(all(file.exists(file.path(dir, "instructor", c("anna", "ben"),
                                        "exercise.rds"))))
  expect_true(any(grepl("Student: anna", exs$anna$brief)))
})
