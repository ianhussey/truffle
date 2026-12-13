# Add Careless Responders

Replaces the item responses of a proportion of participants with
careless response patterns, as produced by inattentive participants or
bots. Careless responses weaken (or, if concentrated in one condition,
distort) the effects in the data, so whether they are found and excluded
changes the answer.

## Usage

``` r
dirt_careless(
  .data,
  prop = 0.05,
  types = c("straightline", "midpoint", "alternate", "random"),
  cols = NULL,
  col_pattern = "^X",
  by_condition = NULL,
  time_col = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- prop:

  Proportion of participants (rows) who respond carelessly. Default
  0.05.

- types:

  Character vector of patterns to sample from. Default all four.

- cols:

  Optional character vector of item columns. If `NULL`, the items in the
  answer key from
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  are used, or else columns matching `col_pattern`.

- col_pattern:

  Regular expression selecting item columns when `cols` is `NULL` and
  there is no answer key. Default `"^X"`.

- by_condition:

  Optional named numeric vector of relative weights per condition, e.g.
  `c(control = 1, treatment = 3)`, to make careless responding more
  common in some conditions. Requires a `condition` column.

- time_col:

  Optional name of a numeric column (e.g., a completion time) that is
  shortened to 15 to 40 percent of its value for careless participants,
  as speeding usually comes with careless responding.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the careless responses. The attribute `"careless"` is a
data frame giving the `row` and `type` of each careless participant.

## Details

Patterns (sampled per careless participant from `types`):

- `"straightline"`: the same response to every item (often the first or
  last option);

- `"midpoint"`: the middle response option to every item;

- `"alternate"`: alternating responses, e.g. 1, 7, 1, 7;

- `"random"`: uniformly random responses.

## See also

[`dirt_checks()`](https://ianhussey.github.io/truffle/reference/dirt_checks.md)
to add attention checks that careless participants tend to fail.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 50, n_items = c(5, 5), seed = 1)
messy <- dirt_careless(dat, prop = 0.1, seed = 1)
head(attr(messy, "careless"))
#>   row         type
#> 1   1 straightline
#> 2  14 straightline
#> 3  34 straightline
#> 4  39     midpoint
#> 5  43     midpoint
#> 6  51     midpoint

# Careless responding concentrated in the treatment group biases d
biased <- dirt_careless(dat, prop = 0.2, types = "midpoint",
                        by_condition = c(control = 1, treatment = 4),
                        seed = 1)
truffle_check(dat)$cohens_d
#>   X1   X2 
#> 0.17 0.31 
truffle_check(biased)$cohens_d
#>   X1   X2 
#> 0.15 0.27 
```
