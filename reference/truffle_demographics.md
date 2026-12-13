# Add Clean Demographics Columns

This function augments a data frame with simulated demographic variables
(`age`, `gender`) using only clean entries. Ages are numeric values
sampled uniformly from `age_min` to `age_max`. Genders are sampled from
the names of `gender_probs` according to their probabilities.

## Usage

``` r
truffle_demographics(
  .data,
  gender_probs = c(male = 0.29, female = 0.68, nonbinary = 0.03),
  age_min = 18L,
  age_max = 45L,
  age_r = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame. Should contain an `id` column if you want `age` and
  `gender` placed after it.

- gender_probs:

  A **named** numeric vector giving probabilities for gender categories
  (e.g., `c(male = 0.30, female = 0.70)` or
  `c(male = .29, female = .68, nonbinary = .03)`). Will be normalized to
  sum to 1.

- age_min, age_max:

  Integer bounds for the uniform age draw (default 18 to 45).

- age_r:

  Optional named numeric vector of target correlations between age and
  scale sum scores, named by scale label (e.g., `c(X1 = .3)`), so that
  age is a meaningful covariate. Ages keep their uniform distribution
  and are assigned to participants so that the correlation is
  approximately the target (exact in expectation for one scale; with
  several scales the targets are combined assuming the scales are
  uncorrelated). Scales are found from the answer key added by
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md),
  or else from item names like `X1_item1`. The target and observed
  correlations are added to the answer key as `covariates`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame containing all original columns of `.data`, plus two new
columns:

- age:

  Integer values sampled uniformly between `age_min` and `age_max`.

- gender:

  Character values drawn from the names of `gender_probs`.

If `id` exists, columns are ordered `id`, `age`, `gender`, then the
remaining columns. If `id` is absent, `age` and `gender` are moved to
the front.

## Examples

``` r
set.seed(123)
df <- data.frame(id = 1:5)
truffle_demographics(df, gender_probs = c(male = .4, female = .6))
#>   id age gender
#> 1  1  32 female
#> 2  2  36   male
#> 3  3  31 female
#> 4  4  20 female
#> 5  5  27   male

# Age as a covariate that correlates with the outcome
dat <- truffle_likert(n_per_condition = 100, n_items = 5, seed = 1) |>
  truffle_demographics(age_r = c(X1 = .4))
truffle_key(dat)$covariates
#>   covariate scale target_r observed_r
#> 1       age    X1      0.4   0.346357
```
