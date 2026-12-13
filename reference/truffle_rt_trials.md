# Generate Trial-Level Reaction Time Data

Simulates a reaction time task at the level of single trials, such as a
Stroop or flanker task: every participant does `n_trials` trials in each
of two within-participant conditions, presented in random order.
Reaction times follow a shifted lognormal distribution with
participant-level differences in overall speed and in the size of the
effect. Some trials are errors, some are anticipations (implausibly
fast) and some are lapses of attention (very slow), so the result
depends on how trials are excluded and aggregated, as with real data.

## Usage

``` r
truffle_rt_trials(
  n_participants = 40,
  n_trials = 60,
  condition_names = c("congruent", "incongruent"),
  effect_ms = 50,
  sd_effect_ms = 25,
  shift = 250,
  meanlog = 6,
  sdlog = 0.35,
  sd_participant = 0.15,
  p_error = 0.05,
  p_fast = 0.01,
  p_slow = 0.01,
  seed = NULL
)
```

## Arguments

- n_participants:

  Number of participants. Default 40.

- n_trials:

  Trials per condition per participant. Default 60.

- condition_names:

  Names of the two conditions; the effect is the second minus the first.
  Default `c("congruent", "incongruent")`.

- effect_ms:

  Mean effect in milliseconds. Default 50.

- sd_effect_ms:

  SD of the effect between participants. Default 25.

- shift:

  Non-decision time in ms (the shift of the lognormal). Default 250.

- meanlog, sdlog:

  Mean and SD of the lognormal on the log scale, for the first
  condition. Defaults 6 and 0.35 (median RT about 650 ms).

- sd_participant:

  SD of participants' overall speed on the log scale. Default 0.15.

- p_error:

  Proportion of error trials. Default 0.05.

- p_fast:

  Proportion of anticipations (50 to 149 ms). Default 0.01.

- p_slow:

  Proportion of lapses (2,500 to 8,000 ms). Default 0.01.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame with one row per trial: `id`, `trial`, `condition`, `rt`
(ms) and `correct` (1 or 0), with an answer key (see
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)).
The key's `participants` holds each participant's true effect,
`outliers` the anticipation and lapse trials, and `results` the effect
(the mean of participants' differences between condition means), Cohen's
d_z and a paired t-test for three analysis pipelines: all trials;
correct trials only; and correct trials from 150 to 2,500 ms.

## See also

[`truffle_reaction_times()`](https://ianhussey.github.io/truffle/reference/truffle_reaction_times.md)
for a vector of reaction times.

## Examples

``` r
rt <- truffle_rt_trials(n_participants = 20, n_trials = 40, seed = 1)
head(rt)
#>   id trial   condition  rt correct
#> 1  1     1 incongruent 558       1
#> 2  1     2 incongruent 623       1
#> 3  1     3   congruent 489       1
#> 4  1     4   congruent 561       1
#> 5  1     5 incongruent 619       1
#> 6  1     6   congruent 623       1
truffle_key(rt)$results
#>                      pipeline n_trials n_participants mean_congruent
#> 1                  all trials     1600             20       743.1712
#> 2              correct trials     1526             20       746.4904
#> 3 correct trials, 150-2500 ms     1486             20       705.2875
#>   mean_incongruent effect_ms       d_z        t df            p
#> 1         801.6087  58.43750 0.3396197 1.518826 19 1.452716e-01
#> 2         806.1057  59.61534 0.3341464 1.494348 19 1.515077e-01
#> 3         738.3956  33.10811 1.1136345 4.980325 19 8.307169e-05
```
