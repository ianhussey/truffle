# Are the effects right?

``` r

library(truffle)
library(knitr)
```

[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
takes targets such as `alpha = .80` and `approx_d_between_groups = 0.5`.
This article simulates many datasets to show how closely the observed
effects match those targets, and why some differ systematically. The
short answer: the targets describe the continuous latent model the data
are drawn from, while students analyze integer Likert sum scores.
Turning continuous responses into a few response options lowers
Cronbach’s alpha, and measurement error lowers the observed Cohen’s *d*
and correlations. Both are well-known properties of real questionnaire
data, not bugs. What students must reproduce is the answer key’s
`results`, which are computed from the generated dataset itself, so
grading is unaffected.

Each simulation below generates 30 datasets with 500 participants per
condition (so sampling error is small) and averages the results from the
answer key.

``` r

simulate <- function(reps = 30, ...) {
  res <- lapply(seq_len(reps), function(s) {
    key <- truffle_key(truffle_likert(n_per_condition = 500, seed = s, ...))
    key$results[, c("scale", intersect(c("d", "alpha"), names(key$results)))]
  })
  res <- do.call(rbind, res)
  aggregate(. ~ scale, data = res, FUN = mean)
}
```

## Alpha and the number of response options

truffle sets the item loadings so that the continuous item responses
have the requested alpha, then cuts each item into `n_levels` response
options. Cutting loses information: two people with slightly different
latent responses can give the same answer, which lowers the correlations
between items and so alpha. The fewer the response options, the larger
the loss.

``` r

alpha_grid <- expand.grid(n_levels = c(2, 3, 4, 5, 7, 11),
                          alpha = c(.70, .90))
alpha_grid$observed_alpha <- mapply(function(k, a) {
  simulate(n_items = 6, n_levels = k, alpha = a,
           approx_d_between_groups = 0)$alpha
}, alpha_grid$n_levels, alpha_grid$alpha)

kable(alpha_grid, digits = 2,
      col.names = c("Response options", "Target alpha", "Observed alpha"))
```

| Response options | Target alpha | Observed alpha |
|-----------------:|-------------:|---------------:|
|                2 |          0.7 |           0.57 |
|                3 |          0.7 |           0.64 |
|                4 |          0.7 |           0.66 |
|                5 |          0.7 |           0.68 |
|                7 |          0.7 |           0.69 |
|               11 |          0.7 |           0.69 |
|                2 |          0.9 |           0.81 |
|                3 |          0.9 |           0.86 |
|                4 |          0.9 |           0.87 |
|                5 |          0.9 |           0.88 |
|                7 |          0.9 |           0.89 |
|               11 |          0.9 |           0.90 |

With 4 or more response options, observed alpha is within about .03 of
the target. With 3 options it is about .05 lower, and with binary items
about .1 lower. If you need a particular observed alpha with few
response options, ask for a higher target. Floor and ceiling effects
(`response_shift`) also lower alpha, because responses pile up in the
end categories:

``` r

shift <- sapply(c(0, -1, -2), function(sh) {
  simulate(n_items = 6, n_levels = 5, alpha = .80,
           approx_d_between_groups = 0, response_shift = sh)$alpha
})
kable(data.frame(response_shift = c(0, -1, -2), observed_alpha = shift),
      digits = 2)
```

| response_shift | observed_alpha |
|---------------:|---------------:|
|              0 |           0.78 |
|             -1 |           0.76 |
|             -2 |           0.69 |

## Cohen’s d is attenuated by measurement error

`approx_d_between_groups` is the difference between the conditions’
latent means, in latent standard deviations. A sum score measures the
latent variable with error, so the observed *d* is smaller:
approximately the latent *d* times the square root of the scale’s
reliability. Coarse response options lower it a little further. This is
why the argument is called *approximate* d.

``` r

d_grid <- expand.grid(n_levels = c(3, 7), alpha = c(.70, .90))
d_grid$observed_d <- NA
d_grid$observed_alpha <- NA
for (i in seq_len(nrow(d_grid))) {
  s <- simulate(n_items = 6, n_levels = d_grid$n_levels[i],
                alpha = d_grid$alpha[i], approx_d_between_groups = 0.5)
  d_grid$observed_d[i] <- s$d
  d_grid$observed_alpha[i] <- s$alpha
}
d_grid$expected_d <- 0.5 * sqrt(d_grid$observed_alpha)

kable(d_grid, digits = 2,
      col.names = c("Response options", "Target alpha", "Observed d",
                    "Observed alpha", "0.5 x sqrt(observed alpha)"))
```

| Response options | Target alpha | Observed d | Observed alpha | 0.5 x sqrt(observed alpha) |
|---:|---:|---:|---:|---:|
| 3 | 0.7 | 0.39 | 0.65 | 0.40 |
| 7 | 0.7 | 0.41 | 0.70 | 0.42 |
| 3 | 0.9 | 0.45 | 0.86 | 0.46 |
| 7 | 0.9 | 0.47 | 0.90 | 0.47 |

The observed *d* tracks 0.5 times the square root of the observed alpha,
and falls slightly below it, mostly because of the coarse response
options. To get an observed *d* close to a value you want, divide it by
the square root of the alpha you expect, e.g. ask for
`approx_d_between_groups = 0.56` to get an observed *d* of about 0.5 at
alpha .80.

## Correlations between scales are attenuated in the same way

`r_among_outcomes` sets the correlation between the latent variables.
The correlation between two sum scores is lower, approximately the
latent correlation times the square root of the product of the two
scales’ alphas.

``` r

r_sim <- t(sapply(1:30, function(s) {
  key <- truffle_key(truffle_likert(study_design = "crosssectional",
                                    n_per_condition = 500,
                                    n_items = c(6, 6), n_levels = 7,
                                    alpha = c(.70, .90),
                                    r_among_outcomes = .50, seed = s))
  c(r = key$r[1, 2], alpha_1 = key$results$alpha[1],
    alpha_2 = key$results$alpha[2])
}))
r_mean <- colMeans(r_sim)

kable(data.frame(target_r = .50,
                 observed_r = r_mean[["r"]],
                 expected_r = .50 * sqrt(r_mean[["alpha_1"]] * r_mean[["alpha_2"]])),
      digits = 2,
      col.names = c("Latent r", "Observed r", "0.5 x sqrt(alpha1 x alpha2)"))
```

| Latent r | Observed r | 0.5 x sqrt(alpha1 x alpha2) |
|---------:|-----------:|----------------------------:|
|      0.5 |       0.39 |                        0.39 |

## Sampling error in a single dataset

The tables above average over large samples. A single exercise dataset
is a sample, and with the sample sizes typical of exercises its effects
vary around the expected value. Here are the observed *d*s of 200
datasets with 30 participants per condition, a target *d* of 0.5 and
alpha .80:

``` r

small_d <- sapply(1:200, function(s) {
  truffle_key(truffle_likert(n_per_condition = 30, n_items = 6,
                             alpha = .80, approx_d_between_groups = 0.5,
                             seed = s))$results$d
})
round(quantile(small_d, c(.05, .25, .5, .75, .95)), 2)
#>   5%  25%  50%  75%  95% 
#> 0.05 0.26 0.45 0.59 0.90
```

So one dataset’s *d* can easily be anywhere from about 0 to 1. That is
why the answer key gives both the `targets` (the population values) and
the `results` (what a correct analysis of this dataset gives), and why
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
compares a student’s results with the `results`. When you write a brief,
describe the effect as “the effect in these data”, not as the target.
