# Run the truffle Shiny app

Opens the point-and-click app that ships with truffle. The app makes a
whole exercise with
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md):
pick a design, a difficulty and a seed, read the brief, codebook and
messy data in the browser, and download the student files and,
separately, the instructor files. The same app is online at
<https://ianhussey.github.io/truffle/app/>, where it runs in your
browser and does not need R.

## Usage

``` r
run_app(app = "truffle", ...)

list_apps()
```

## Arguments

- app:

  Name of the app to run. `list_apps()` gives the apps that are
  available. truffle has one, `"truffle"`.

- ...:

  Passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html), e.g.
  `launch.browser` or `port`.

## Value

`run_app()` is called for its side effect of starting the app and
returns what
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) returns
once the app is closed. `list_apps()` returns a character vector of app
names.

## Details

The app needs the 'shiny' and 'zip' packages, which truffle only
suggests. `run_app()` asks to install them if they are missing.

## Examples

``` r
list_apps()
#> [1] "truffle"
if (interactive()) {
  run_app()
}
```
