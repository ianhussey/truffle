# Make Category Labels Inconsistent

Writes some entries of categorical columns (e.g., `condition`) in
inconsistent ways: stray spaces, different case, abbreviations, typos,
or synonyms. [`table()`](https://rdrr.io/r/base/table.html) then shows
more categories than there really are, and students must harmonize them
before analysis.

## Usage

``` r
dirt_categories(
  .data,
  cols = "condition",
  prop = 0.1,
  types = c("space", "case", "abbreviation", "typo", "synonym"),
  synonyms = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- cols:

  Character vector of columns to modify. Default `"condition"`.

- prop:

  Proportion of entries per column to change. Default 0.1.

- types:

  Kinds of change to sample from: `"space"` (leading or trailing
  spaces), `"case"`, `"abbreviation"` (the first 3 to 4 letters, e.g.
  `"ctrl"`-style), `"typo"` and `"synonym"`.

- synonyms:

  Optional named list of alternative labels for each value, e.g.
  `list(control = c("waitlist", "no intervention"))`. Used by
  `"synonym"`; values without synonyms get another type of change.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the modified columns as character.

## Examples

``` r
dat <- data.frame(condition = rep(c("control", "treatment"), each = 20))
messy <- dirt_categories(dat, prop = 0.3,
                         synonyms = list(control = "ctrl group"), seed = 1)
table(messy$condition)
#> 
#>     CONTROL     Control   TREATMENT   Treatment     control   control   
#>           1           1           1           1          15           2 
#>  ctrl group   treatment  treatment  treatment     tremtment 
#>           1          13           2           2           1 
```
