test_that("the app ships with the package", {
  expect_identical(list_apps(), "truffle")
  dir <- system.file("apps", "truffle", package = "truffle")
  expect_true(file.exists(file.path(dir, "app.R")))
  expect_true(file.exists(file.path(dir, "www", "logo.png")))
})

test_that("run_app() rejects unknown apps", {
  expect_error(run_app("nope"), "must be one of")
})

test_that("the app makes an exercise", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("zip")
  app <- shiny::shinyAppDir(system.file("apps", "truffle", package = "truffle"))
  shiny::testServer(app, {
    session$setInputs(student_id = "", seed = 1, design = "between",
                      difficulty = "easy", n = 20, randomize = TRUE)
    session$setInputs(run = 1)
    expect_match(output$brief, "\\S")
    expect_true(nrow(vals$ex$dirty) > 0)
  })
})
