#' Run the truffle Shiny app
#'
#' Opens the point-and-click app that ships with truffle. The app makes a
#' whole exercise with [truffle_exercise()]: pick a design, a difficulty and
#' a seed, read the brief, codebook and messy data in the browser, and
#' download the student files and, separately, the instructor files. The same
#' app is online at \url{https://ianhussey.github.io/truffle/app/}, where it
#' runs in your browser and does not need R.
#'
#' The app needs the 'shiny' and 'zip' packages, which truffle only
#' suggests. `run_app()` asks to install them if they are missing.
#'
#' @param app Name of the app to run. `list_apps()` gives the apps that are
#'   available. truffle has one, `"truffle"`.
#' @param ... Passed to [shiny::runApp()], e.g. `launch.browser` or `port`.
#'
#' @return `run_app()` is called for its side effect of starting the app and
#'   returns what [shiny::runApp()] returns once the app is closed.
#'   `list_apps()` returns a character vector of app names.
#'
#' @examples
#' list_apps()
#' if (interactive()) {
#'   run_app()
#' }
#' @export
run_app <- function(app = "truffle", ...) {
  app <- rlang::arg_match(app, list_apps())
  rlang::check_installed(c("shiny", "zip"), reason = "to run the truffle app.")
  shiny::runApp(system.file("apps", app, package = "truffle"),
                display.mode = "normal", ...)
}

#' @rdname run_app
#' @export
list_apps <- function() {
  list.files(system.file("apps", package = "truffle"))
}
