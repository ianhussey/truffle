# Generate data with known effects

The `truffle_` functions generate the clean data: datasets with known
effects (*truffles*) for students to rediscover. Each dataset carries an
answer key with the values it was generated from and the results a
correct analysis of that exact dataset gives. This article shows the
designs and options. To turn a dataset into an exercise, see
[`vignette("dirt", package = "truffle")`](https://ianhussey.github.io/truffle/articles/dirt.md)
and
[`vignette("truffle", package = "truffle")`](https://ianhussey.github.io/truffle/articles/truffle.md);
to see how closely the generated effects match the requested ones, see
the article “Are the effects right?” on the package website.

``` r

library(truffle)
library(dplyr)
library(tidyr)
library(knitr)
```

## Create a truffle

### Generate clean data

The
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
function generates item-level Likert data for a between-groups
experiment with:

- Two conditions (control vs. treatment, renameable)
- An arbitrary number of outcome scales
- A known Cronbach’s alpha for each scale
- A known number of items per scale
- A known number of Likert response options (`1:k`)
- Known correlations between the latent scale scores
- A known *approximate* Cohen’s *d* between the two conditions (the
  recovered value differs from the requested one because of reliability,
  and distortion when converting continuous data to Likert)

``` r

dat_truffle <-
  truffle_likert(study_design = "factorial_between2",
                 n_per_condition = 30,
                 factors  = "X1_latent",
                 prefixes = "X1_item",
                 alpha = .70,
                 n_items = 5,
                 n_levels = 7,
                 approx_d_between_groups = 0.50,
                 seed = 42)

dat_truffle |>
  head() |>
  kable()
```

|  id | condition | X1_item1 | X1_item2 | X1_item3 | X1_item4 | X1_item5 |
|----:|:----------|---------:|---------:|---------:|---------:|---------:|
|   1 | control   |        6 |        5 |        4 |        6 |        2 |
|   2 | control   |        3 |        5 |        4 |        3 |        2 |
|   3 | control   |        5 |        6 |        5 |        6 |        5 |
|   4 | control   |        5 |        4 |        6 |        6 |        3 |
|   5 | control   |        4 |        5 |        3 |        2 |        4 |
|   6 | control   |        3 |        1 |        5 |        2 |        3 |

### Add demographics

``` r

dat_truffle <- dat_truffle |>
  truffle_demographics()

dat_truffle |>
  head() |>
  kable()
```

|  id | age | gender | condition | X1_item1 | X1_item2 | X1_item3 | X1_item4 | X1_item5 |
|----:|----:|:-------|:----------|---------:|---------:|---------:|---------:|---------:|
|   1 |  25 | female | control   |        6 |        5 |        4 |        6 |        2 |
|   2 |  21 | male   | control   |        3 |        5 |        4 |        3 |        2 |
|   3 |  23 | female | control   |        5 |        6 |        5 |        6 |        5 |
|   4 |  27 | female | control   |        5 |        4 |        6 |        6 |        3 |
|   5 |  45 | male   | control   |        4 |        5 |        3 |        2 |        4 |
|   6 |  44 | female | control   |        3 |        1 |        5 |        2 |        3 |

### Calculate sum scores by scale

``` r

dat_truffle_sumscores <- dat_truffle |>
  truffle_sum_scores_by_scale() |>
  select(condition, X1_sum)

# N, M, SD per condition
dat_truffle_sumscores |>
  pivot_longer(cols = starts_with("X"),
               names_to = "scale",
               values_to = "sum_score") |>
  group_by(scale, condition) |>
  summarize(n = n(),
            mean = round(mean(sum_score, na.rm = TRUE), 2),
            sd = round(sd(sum_score, na.rm = TRUE), 2),
            .groups = "drop") |>
  kable()
```

| scale  | condition |   n |  mean |   sd |
|:-------|:----------|----:|------:|-----:|
| X1_sum | control   |  30 | 19.53 | 4.24 |
| X1_sum | treatment |  30 | 21.80 | 4.48 |

### Check the generated data

[`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md)
recovers Cohen’s *d* per scale, the correlation matrix among sum scores,
Cronbach’s alpha, and item-level histograms by condition. It also works
for cross-sectional data, where it skips Cohen’s *d*.

``` r

check <- truffle_check(dat_truffle)

check$cohens_d
#>   X1 
#> 0.52
check$r
#>    X1
#> X1  1
check$alpha
#>   X1 
#> 0.55
check$item_histograms
```

![](generate_files/figure-html/unnamed-chunk-5-1.png)

### The answer key

Every dataset from
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
carries an answer key.
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)
returns the values the data were generated from (`targets`, `target_r`),
which items belong to which scale (`items`), and the results a correct
analysis of this exact clean dataset gives (`results`, `r`): N, M and SD
per condition, Cohen’s *d* with a 95% confidence interval, Student’s
*t*-test, and Cronbach’s alpha. Students should match the sample
results, not the population targets.

``` r

key <- truffle_key(dat_truffle)

key$targets |>
  kable()
```

| scale | prefix  | n_items | n_levels | alpha | approx_d |
|:------|:--------|--------:|---------:|------:|---------:|
| X1    | X1_item |       5 |        7 |   0.7 |      0.5 |

``` r


key$results |>
  kable(digits = 2)
```

| scale | n | n_control | mean_control | sd_control | n_treatment | mean_treatment | sd_treatment | d | d_ci_lower | d_ci_upper | t | df | p | alpha |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| X1 | 60 | 30 | 19.53 | 4.24 | 30 | 21.8 | 4.48 | 0.52 | 0.01 | 1.03 | 2.01 | 58 | 0.05 | 0.55 |

Extract the key right after generating the data: some operations, such
as [`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
or writing to a file, drop it.

### Reverse-keyed items

Most real questionnaires include negatively worded items that must be
reversed before scoring. `reverse_items` reverse-keys either a number of
randomly chosen items per scale or the named items. The key records
which ones, and its results are computed on correctly keyed scores.

``` r

dat_rev <- truffle_likert(n_per_condition = 100,
                          n_items = 6,
                          n_levels = 7,
                          approx_d_between_groups = 0.5,
                          reverse_items = 2,
                          seed = 42)

truffle_key(dat_rev)$items |>
  kable()
```

| item     | scale | reversed |
|:---------|:------|:---------|
| X1_item1 | X1    | FALSE    |
| X1_item2 | X1    | TRUE     |
| X1_item3 | X1    | TRUE     |
| X1_item4 | X1    | FALSE    |
| X1_item5 | X1    | FALSE    |
| X1_item6 | X1    | FALSE    |

``` r


# forgetting to reverse them lowers alpha and attenuates d
dat_rev |>
  snuffle_sum_scores("X1_", min = 1, max = 7) |>
  group_by(condition) |>
  summarize(mean_naive = mean(X1_sumscore))
#> # A tibble: 2 × 2
#>   condition mean_naive
#>   <chr>          <dbl>
#> 1 control         23.9
#> 2 treatment       24.8

reversed <- truffle_key(dat_rev)$items$item[truffle_key(dat_rev)$items$reversed]

dat_rev |>
  snuffle_sum_scores("X1_", min = 1, max = 7, reverse = reversed) |>
  group_by(condition) |>
  summarize(mean_correct = mean(X1_sumscore))
#> # A tibble: 2 × 2
#>   condition mean_correct
#>   <chr>            <dbl>
#> 1 control           23.5
#> 2 treatment         26.0
```

[`truffle_sum_scores_by_scale()`](https://ianhussey.github.io/truffle/reference/truffle_sum_scores_by_scale.md)
reads the key too, so for the instructor it reverses these items
automatically (and gives the same means as `mean_correct`). Once the
data have lost their key, for example after being written to a file,
nothing tells it which items to reverse.

## More complicated truffles

### Multiple correlated outcomes

``` r

dat_complex <-
  truffle_likert(n_per_condition = 100,
                 factors  = c("X1_latent", "X2_latent", "X3_latent"),
                 prefixes = c("X1_item", "X2_item", "X3_item"),
                 alpha = c(.70, .75, .80),
                 n_items = c(6, 5, 7),
                 n_levels = 7,
                 r_among_outcomes = 0.50,
                 approx_d_between_groups = c(0.50, 0.20, 1.00),
                 seed = 42)

complex_check <- truffle_check(dat_complex)
complex_check$cohens_d
#>   X1   X2   X3 
#> 0.49 0.30 0.70
complex_check$r
#>      X1   X2   X3
#> X1 1.00 0.31 0.34
#> X2 0.31 1.00 0.35
#> X3 0.34 0.35 1.00
```

### Cross-sectional data

The cross-sectional design lets you specify a full latent correlation
matrix among outcomes and recover it from the sum scores.

``` r

R <- matrix(c( 1, .1, .3,
              .1,  1, .5,
              .3, .5,  1),
            3, 3, byrow = TRUE)

dat_cs <-
  truffle_likert(study_design = "crosssectional",
                 n_per_condition = 500,
                 factors  = c("X1_latent", "X2_latent", "X3_latent"),
                 prefixes = c("X1_item", "X2_item", "X3_item"),
                 alpha = c(.90, .90, .70),
                 n_items = c(10, 7, 15),
                 r_among_outcomes = R,
                 n_levels = c(10, 7, 7),
                 seed = 42) |>
  snuffle_sum_scores("X1_", min = 1, max = 10, id_col = "id") |>
  snuffle_sum_scores("X2_", min = 1, max = 7,  id_col = "id") |>
  snuffle_sum_scores("X3_", min = 1, max = 7,  id_col = "id")

dat_cs |>
  select(X1_sumscore, X2_sumscore, X3_sumscore) |>
  cor() |>
  round(2) |>
  kable()
```

|             | X1_sumscore | X2_sumscore | X3_sumscore |
|:------------|------------:|------------:|------------:|
| X1_sumscore |        1.00 |        0.13 |        0.24 |
| X2_sumscore |        0.13 |        1.00 |        0.33 |
| X3_sumscore |        0.24 |        0.33 |        1.00 |

### More than two conditions and unequal group sizes

`condition_names` can name any number of conditions, and
`n_per_condition` can give a different size for each. By default every
condition after the first differs from it by `approx_d_between_groups`;
`latent_means` sets each condition’s latent mean directly. With more
than two conditions, the answer key reports a one-way ANOVA instead of a
*t*-test.

``` r

dat_k <- truffle_likert(n_items = 6,
                        n_per_condition = c(60, 45, 45),
                        condition_names = c("waitlist", "CBT", "ACT"),
                        latent_means = c(0, 0.6, 0.3),
                        seed = 42)

truffle_key(dat_k)$results |>
  kable(digits = 2)
```

| scale | n | n_waitlist | mean_waitlist | sd_waitlist | n_CBT | mean_CBT | sd_CBT | n_ACT | mean_ACT | sd_ACT | F | df1 | df2 | p | eta_sq | alpha |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| X1 | 150 | 60 | 23.52 | 5.05 | 45 | 26.76 | 6.84 | 45 | 24.18 | 5.24 | 4.41 | 2 | 147 | 0.01 | 0.06 | 0.69 |

### Questionnaire-like scales

`scales` takes presets modeled on common questionnaires: the same number
of items and response options, a typical alpha, and the same
reverse-keyed item positions. Item columns are named after the scale
(e.g., `RSES_item2`). No item wording is included.

``` r

truffle_scale_presets()[, 1:5] |>
  kable()
```

| scale | description                       | n_items | n_levels | alpha |
|:------|:----------------------------------|--------:|---------:|------:|
| PHQ9  | Depression, PHQ-9-like            |       9 |        4 |  0.89 |
| GAD7  | Generalised anxiety, GAD-7-like   |       7 |        4 |  0.92 |
| BDI2  | Depression, BDI-II-like           |      21 |        4 |  0.91 |
| RSES  | Self-esteem, Rosenberg-like       |      10 |        4 |  0.88 |
| PSS10 | Perceived stress, PSS-10-like     |      10 |        5 |  0.85 |
| SWLS  | Satisfaction with life, SWLS-like |       5 |        7 |  0.87 |
| BFIE  | Extraversion, BFI-like            |       8 |        5 |  0.86 |

``` r


dat_q <- truffle_likert(scales = c("PHQ9", "RSES"),
                        n_per_condition = 80,
                        approx_d_between_groups = c(-0.4, 0.3),
                        seed = 42)

truffle_key(dat_q)$items |>
  filter(reversed) |>
  kable()
```

| item       | scale | reversed |
|:-----------|:------|:---------|
| RSES_item2 | RSES  | TRUE     |
| RSES_item5 | RSES  | TRUE     |
| RSES_item6 | RSES  | TRUE     |
| RSES_item8 | RSES  | TRUE     |
| RSES_item9 | RSES  | TRUE     |

### Covariates and null effects

`truffle_demographics(age_r = ...)` assigns ages so that age correlates
with a scale’s sum score, giving students a covariate to adjust for.
`p_null` in
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
gives each scale a chance of having no effect at all, so students cannot
assume there is always something to find. Both are recorded in the
answer key.

``` r

dat_cov <- truffle_likert(n_items = c(5, 5),
                          n_per_condition = 100,
                          p_null = 0.5,
                          seed = 1) |>
  truffle_demographics(age_r = c(X1 = 0.3))

truffle_key(dat_cov)$targets |>
  kable()
```

| scale | prefix  | n_items | n_levels | alpha | approx_d |
|:------|:--------|--------:|---------:|------:|---------:|
| X1    | X1_item |       5 |        7 |   0.7 |        0 |
| X2    | X2_item |       5 |        7 |   0.7 |        0 |

``` r


truffle_key(dat_cov)$covariates |>
  kable(digits = 2)
```

| covariate | scale | target_r | observed_r |
|:----------|:------|---------:|-----------:|
| age       | X1    |      0.3 |       0.29 |

### Floor and ceiling effects

`response_shift` moves all responses on a scale up or down before they
are cut into response options, giving the floor and ceiling effects and
skewed distributions common for, e.g., symptom questionnaires in
community samples. The latent effect is unchanged, but the observed
effect can be attenuated.

``` r

dat_floor <- truffle_likert(n_items = 5, n_levels = 4,
                            n_per_condition = 200,
                            response_shift = -1.5,
                            seed = 1)

table(dat_floor$X1_item1)
#> 
#>   1   2   3   4 
#> 265 105  25   5

truffle_key(dat_floor)$results[, c("scale", "d", "p")] |>
  kable(digits = 2)
```

| scale |    d |   p |
|:------|-----:|----:|
| X1    | 0.35 |   0 |

### Pre-post and mixed designs

[`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
measures every scale twice. With one condition it is a pre-post design;
with two or more it is a mixed design (e.g., a 2 x 2 randomized
controlled trial), where `approx_d_change` is the condition-by-time
interaction. The data are in wide format, so students may need to
reshape them.

``` r

dat_rct <- truffle_prepost(n_per_condition = 60,
                           n_items = 4,
                           approx_d_change = 0.6,
                           r_prepost = 0.6,
                           seed = 1)

names(dat_rct)
#>  [1] "id"            "condition"     "X1_item1_pre"  "X1_item2_pre" 
#>  [5] "X1_item3_pre"  "X1_item4_pre"  "X1_item1_post" "X1_item2_post"
#>  [9] "X1_item3_post" "X1_item4_post"

truffle_key(dat_rct)$results[, c("scale", "mean_control_pre", "mean_control_post",
                                 "mean_treatment_pre", "mean_treatment_post",
                                 "d", "p")] |>
  kable(digits = 2)
```

| scale | mean_control_pre | mean_control_post | mean_treatment_pre | mean_treatment_post | d | p |
|:---|---:|---:|---:|---:|---:|---:|
| X1 | 16.22 | 16.18 | 15.08 | 18.22 | 0.64 | 0 |

### Trial-level reaction times

[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)
simulates a reaction time task (e.g., Stroop) at the level of single
trials, with errors, anticipations and lapses of attention. The answer
depends on how trials are excluded and aggregated, and the key gives the
results for three common pipelines.

``` r

dat_rt <- truffle_rt_trials(n_participants = 40, n_trials = 60, seed = 1)

head(dat_rt)
#>   id trial   condition  rt correct
#> 1  1     1 incongruent 778       0
#> 2  1     2   congruent 721       0
#> 3  1     3 incongruent 600       1
#> 4  1     4   congruent 751       1
#> 5  1     5 incongruent 621       1
#> 6  1     6 incongruent 554       1

truffle_key(dat_rt)$results[, c("pipeline", "n_trials", "effect_ms", "d_z", "p")] |>
  kable(digits = 2)
```

| pipeline                    | n_trials | effect_ms |  d_z |    p |
|:----------------------------|---------:|----------:|-----:|-----:|
| all trials                  |     4800 |     33.18 | 0.28 | 0.09 |
| correct trials              |     4573 |     28.39 | 0.22 | 0.16 |
| correct trials, 150-2500 ms |     4477 |     55.02 | 1.40 | 0.00 |
