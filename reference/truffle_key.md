# Answer Key for a Generated Dataset

Returns the answer key that
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md),
[`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
and
[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)
attach to every dataset they generate. The key holds both the population
values the data were generated from and the results a perfect analysis
of this exact clean dataset gives, so students' answers can be checked
against it.

## Usage

``` r
truffle_key(.data)
```

## Arguments

- .data:

  A data frame returned by
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  (possibly piped through other `truffle_` or `dirt_` functions), or the
  list it returns when `return_continuous = TRUE`.

## Value

A list with:

- `design`:

  The study design: `"factorial_between2"`, `"factorial_between"`,
  `"crosssectional"`, `"prepost"` (see
  [`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md),
  whose key also has `times`, and whose `items` have a `time` column) or
  `"rt_trials"` (see
  [`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md),
  whose key has `participants` and `outliers` instead of `items`).

- `n`:

  Named integer vector: the number of participants per condition, or the
  total N for cross-sectional data.

- `targets`:

  A data frame with one row per scale: the scale label, item prefix,
  number of items, number of response options, target Cronbach's alpha,
  and (between-groups designs) the approximate latent Cohen's d.

- `target_r`:

  The latent correlation matrix among scales.

- `items`:

  A data frame with one row per item: the item column, its scale, and
  whether it is reverse-keyed.

- `results`:

  A data frame with one row per scale with the results for this sample,
  computed on correctly keyed sum scores: N, M and SD (per condition for
  between-groups designs), Cronbach's alpha, and for two groups Cohen's
  d with a 95\\ t-test (t, df, p), or for more than two groups a one-way
  ANOVA (F, df1, df2, p, eta squared).

- `latent_means`:

  Between-groups designs: the latent mean of each scale (rows) in each
  condition (columns).

- `covariates`:

  If added by
  [`truffle_demographics()`](https://ianhussey.github.io/truffle/reference/truffle_demographics.md):
  the target and observed correlations between age and each scale's sum
  score.

- `r`:

  The correlation matrix among the sample's sum scores.

- `seed`:

  The seed passed to
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md),
  or `NULL`.

- `versions`:

  The versions of R, truffle and lavaan that generated the data (see
  Reproducibility).

## Details

The key is stored as the attribute `"truffle_key"`. Most dplyr verbs
keep it, but some operations (e.g.,
[`rbind()`](https://rdrr.io/r/base/cbind.html),
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html),
writing to and reading from a file) drop it, so extract it with
`truffle_key()` right after generating the data.

## Reproducibility

The same seed gives the same data with the same versions of truffle and
lavaan. The simulation code of lavaan (used to generate Likert data) can
change between its versions, and new truffle versions may add dirt or
change defaults, so data generated from a seed on another computer can
differ. To grade students' work later, save the exercise or its answer
key (e.g. with [`saveRDS()`](https://rdrr.io/r/base/readRDS.html);
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
writes `instructor/key.rds`) rather than relying on regenerating it, and
compare `versions` with the installed versions when you do regenerate.

## See also

[`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md)
to recompute the main results from a dataset.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 50, n_items = c(5, 4),
                      reverse_items = 1, seed = 1)
key <- truffle_key(dat)
key$targets
#>   scale  prefix n_items n_levels alpha approx_d
#> 1    X1 X1_item       5        7   0.7      0.5
#> 2    X2 X2_item       4        7   0.7      0.5
key$items
#>       item scale reversed
#> 1 X1_item1    X1     TRUE
#> 2 X1_item2    X1    FALSE
#> 3 X1_item3    X1    FALSE
#> 4 X1_item4    X1    FALSE
#> 5 X1_item5    X1    FALSE
#> 6 X2_item1    X2    FALSE
#> 7 X2_item2    X2    FALSE
#> 8 X2_item3    X2    FALSE
#> 9 X2_item4    X2     TRUE
key$results
#>   scale   n n_control mean_control sd_control n_treatment mean_treatment
#> 1    X1 100        50        20.24   5.081218          50          21.22
#> 2    X2 100        50        16.20   4.566962          50          17.78
#>   sd_treatment         d  d_ci_lower d_ci_upper         t df         p
#> 1     5.007301 0.1942750 -0.19864135  0.5871914 0.9713752 98 0.3337529
#> 2     4.990971 0.3302906 -0.06436589  0.7249470 1.6514528 98 0.1018471
#>       alpha
#> 1 0.6707186
#> 2 0.6880030
```
