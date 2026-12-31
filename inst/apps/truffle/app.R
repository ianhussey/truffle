# app.R: make truffle exercises in the browser
#
# Run with truffle::run_app(). Online: https://ianhussey.github.io/truffle/app/
# The pkgdown workflow publishes the online version, with .github/build-app.R.

# ---- Packages ----
library(shiny)
library(truffle)
library(zip)

designs <- c(
  "Between-groups experiment" = "between",
  "Cross-sectional survey" = "crosssectional",
  "Pre-post (mixed) design" = "prepost",
  "Reaction-time experiment (trial level)" = "rt"
)

# As in shiny, but also works if the app runs in the browser. There, Chrome
# cancels downloads of links with the attribute `download`, because it does not
# ask the service worker that has the file. Browsers save the file without it too.
downloadButton <- function(...) {
  button <- shiny::downloadButton(...)
  button$attribs$download <- NULL
  button
}

# ---- UI ----
ui <- fluidPage(
  title = "truffle",
  titlePanel(
    title = span(
      img(src = "logo.png", height = 90),
      "truffle: data-cleaning exercises"
    )
  ),
  sidebarLayout(
    sidebarPanel(
      textInput("student_id", "Student or project id (optional)", value = ""),
      numericInput("seed", "Seed", value = 42, min = 1, step = 1),
      selectInput("design", "Design", choices = designs, selected = "between"),
      selectInput("difficulty", "Difficulty",
                  choices = c("easy", "medium", "hard"), selected = "easy"),
      numericInput(
        "n",
        "Participants per condition (in total for cross-sectional and reaction-time designs)",
        value = 60, min = 5, step = 1
      ),
      checkboxInput("randomize", "Draw the study at random", value = TRUE),
      conditionalPanel(
        "!input.randomize && input.design != 'rt'",
        numericInput("outcomes", "Number of scales", value = 2, min = 1, step = 1),
        numericInput("items", "Items per scale", value = 6, min = 2, step = 1),
        numericInput("response_options", "Number of response options (1-to-N)",
                     value = 7, min = 2, step = 1),
        numericInput("alpha", "Approximate Cronbach's alpha", value = 0.80,
                     min = 0.05, max = 0.99, step = 0.01),
        numericInput("r", "Approximate r among scales", value = 0.3,
                     min = -0.99, max = 0.99, step = 0.01),
        conditionalPanel(
          "input.design != 'crosssectional'",
          numericInput("d", "Approximate Cohen's d between groups", value = 0.5,
                       step = 0.01)
        )
      ),
      actionButton("run", "Make exercise"),
      br(), br(),
      downloadButton("download_student", "Student files (ZIP)"),
      br(), br(),
      downloadButton("download_instructor", "Instructor files (ZIP)"),
      helpText("Hand out only the student files. The instructor files hold",
               "the solution and the answer key; grade with",
               "truffle_grade(cleaned, readRDS('exercise.rds')).")
    ),
    mainPanel(
      h4("Brief"),
      verbatimTextOutput("brief"),
      tags$hr(),
      h4("Codebook"),
      tableOutput("codebook"),
      tags$hr(),
      h4("Data (messy, first 10 rows)"),
      tableOutput("dirty_head")
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {
  vals <- reactiveValues(ex = NULL, dir = NULL)

  # arguments that override the randomized study
  custom_args <- function() {
    if (isTRUE(input$randomize) || input$design == "rt") return(list())
    k <- input$outcomes
    args <- list(
      n_items = rep(input$items, k),
      n_levels = input$response_options,
      alpha = rep(input$alpha, k),
      r_among_outcomes = input$r
    )
    if (input$design == "between") args$approx_d_between_groups <- input$d
    if (input$design == "prepost") args$approx_d_change <- input$d
    args
  }

  observeEvent(input$run, {
    req(input$n >= 5, input$seed >= 1)
    dir <- tempfile("truffle_exercise_")
    id <- trimws(input$student_id)
    ex <- tryCatch(
      do.call(truffle_exercise, c(list(
        design = input$design,
        n_per_condition = input$n,
        difficulty = input$difficulty,
        randomize = isTRUE(input$randomize),
        seed = input$seed,
        student_ids = if (nzchar(id)) id else NULL,
        dir = dir
      ), custom_args())),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error")
        NULL
      }
    )
    req(ex)
    if (nzchar(id)) ex <- ex[[1]]
    vals$ex <- ex
    vals$dir <- dir
  })

  output$brief <- renderText({
    req(vals$ex)
    paste(vals$ex$brief, collapse = "\n")
  })
  output$codebook <- renderTable({
    req(vals$ex)
    vals$ex$codebook
  })
  output$dirty_head <- renderTable({
    req(vals$ex)
    head(vals$ex$dirty, 10)
  })

  zip_name <- function(part) {
    id <- trimws(input$student_id)
    id <- if (nzchar(id)) gsub("[^A-Za-z0-9_-]", "_", id) else "exercise"
    paste0(id, "_", part, ".zip")
  }
  zip_folder <- function(file, part) {
    files <- vals$ex$files
    files <- if (part == "student") files[1:3] else files[4:6]
    zip::zipr(zipfile = file, files = files, include_directories = FALSE)
  }
  output$download_student <- downloadHandler(
    filename = function() zip_name("student"),
    content = function(file) {
      req(vals$ex)
      zip_folder(file, "student")
    }
  )
  output$download_instructor <- downloadHandler(
    filename = function() zip_name("instructor"),
    content = function(file) {
      req(vals$ex)
      zip_folder(file, "instructor")
    }
  )
}

shinyApp(ui, server)
