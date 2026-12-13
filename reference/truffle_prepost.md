# Generate Likert-Scale Data for Pre-Post and Mixed Designs

Simulates item-level Likert data measured twice (e.g., before and after
an intervention) for one group (a pre-post design) or for two or more
groups (a mixed design, e.g. a 2 x 2 randomized controlled trial with
condition between and time within participants). The data are in wide
format, with one column per item and time point (e.g., `X1_item1_pre`,
`X1_item1_post`), so students may need to reshape them.

## Usage

``` r
truffle_prepost(
  n_per_condition = 100,
  n_items,
  n_levels = 7,
  alpha = 0.7,
  r_among_outcomes = 0.3,
  r_prepost = 0.5,
  approx_d_change = 0.5,
  d_time = NULL,
  condition_names = c("control", "treatment"),
  time_names = c("pre", "post"),
  prefixes = NULL,
  reverse_items = NULL,
  response_shift = 0,
  seed = NULL
)
```

## Arguments

- n_per_condition:

  Participants per condition: one number for all conditions, or one per
  condition.

- n_items:

  Integer vector (length K): items per scale (each \>= 2).

- n_levels:

  Number of response options, scalar or length K. Default 7.

- alpha:

  Target Cronbach's alpha per scale, scalar or length K. Default 0.70.

- r_among_outcomes:

  Latent correlation among scales (a single value or a K x K matrix).
  Default 0.30.

- r_prepost:

  Latent correlation of each scale with itself across time
  (test-retest). Default 0.50.

- approx_d_change:

  Numeric scalar or length K. Extra latent change (in SD units) in every
  condition after the first, relative to the first. Ignored with one
  condition. Default 0.50.

- d_time:

  Numeric scalar or length K. Latent change from the first to the second
  time point in the first condition. Default `NULL`: 0.5 with one
  condition (so a pre-post design has an effect), else 0.

- condition_names:

  Condition names. One name gives a single-group pre-post design.
  Default `c("control", "treatment")`.

- time_names:

  Names of the two time points, used as column suffixes. Default
  `c("pre", "post")`.

- prefixes:

  Item prefixes per scale. Default `X1_item`, `X2_item`, ...

- reverse_items:

  Optional reverse-keyed items: a single whole number (that many random
  items per scale) or item names without the time suffix (e.g.,
  `"X1_item2"`). The same items are reversed at both time points.

- response_shift:

  Shift of all responses before discretization, for floor or ceiling
  effects; see
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md).
  Default 0.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame with `id`, `condition` (when there are two or more
conditions) and the item columns for each time point, with an answer key
(see
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)).
The key's `results` hold, per scale, N, the mean and SD per condition
and time point, Cronbach's alpha at each time point, and the correlation
of sum scores across time. With one condition they hold the mean change,
Cohen's d_z and a paired t-test; with two, Cohen's d and Student's
t-test comparing the change scores between conditions (the
condition-by-time interaction); with more, a one-way ANOVA of the change
scores.

## Details

Latent scores are correlated across time (`r_prepost`) as well as across
scales (`r_among_outcomes`). All groups have latent mean 0 at the first
time point; at the second, the first condition changes by `d_time` and
every other condition by `d_time + approx_d_change`, so
`approx_d_change` is the condition-by-time interaction.

## Examples

``` r
# single-group pre-post
pp <- truffle_prepost(n_per_condition = 60, n_items = 5,
                      condition_names = "students", seed = 1)
head(pp)
#>   id X1_item1_pre X1_item2_pre X1_item3_pre X1_item4_pre X1_item5_pre
#> 1  1            3            7            3            2            5
#> 2  2            5            5            6            6            6
#> 3  3            3            5            4            4            4
#> 4  4            6            4            3            2            2
#> 5  5            5            4            5            6            6
#> 6  6            3            4            5            4            2
#>   X1_item1_post X1_item2_post X1_item3_post X1_item4_post X1_item5_post
#> 1             6             1             6             4             4
#> 2             3             6             4             3             5
#> 3             7             4             5             4             5
#> 4             3             3             2             3             4
#> 5             7             6             6             7             7
#> 6             7             6             7             7             6
truffle_key(pp)$results
#>   scale  n mean_pre   sd_pre mean_post  sd_post mean_change sd_change       d_z
#> 1    X1 60    20.35 4.814614      21.9 5.589639        1.55  5.530884 0.2802445
#>          t df          p alpha_pre alpha_post r_prepost
#> 1 2.170765 59 0.03398442 0.6497764  0.7246573 0.4428124

# 2 x 2 mixed design (RCT)
rct <- truffle_prepost(n_per_condition = 50, n_items = c(5, 4),
                       approx_d_change = 0.6, seed = 1)
truffle_key(rct)$results[, c("scale", "d", "t", "p")]
#>   scale         d        t           p
#> 1    X1 0.6542436 3.271218 0.001478894
#> 2    X2 0.2819297 1.409649 0.161809082
```
