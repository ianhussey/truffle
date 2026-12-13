# Generate Likert-Scale Data for Between-Groups or Cross-Sectional Designs

Simulate item-level Likert data under a multi-factor latent variable
model. Supports: (a) two or more independent groups with latent mean
shifts (`"factorial_between2"` or its synonym `"factorial_between"`),
with equal or unequal group sizes, or (b) a single-group cross-sectional
design with specified latent correlations (`"crosssectional"`).

## Usage

``` r
truffle_likert(
  study_design = "factorial_between2",
  n_per_condition = 100,
  factors = NULL,
  prefixes = NULL,
  alpha = 0.7,
  n_items,
  n_levels = 7,
  r_among_outcomes = 0.3,
  approx_d_between_groups = 0.5,
  condition_names = c("control", "treatment"),
  lv_var = 1,
  x_var = 1,
  return_continuous = FALSE,
  reverse_items = NULL,
  latent_means = NULL,
  p_null = 0,
  scales = NULL,
  response_shift = 0,
  seed = NULL
)
```

## Arguments

- study_design:

  Character scalar. One of `"factorial_between2"` (default),
  `"factorial_between"` (the same; the name reads better for more than
  two groups) or `"crosssectional"`.

- n_per_condition:

  Integer. For between-groups designs: participants per condition,
  either one number for all conditions or one per condition (for unequal
  group sizes). For `"crosssectional"`: total N.

- factors:

  Character vector (length K). Latent factor names. If `NULL`, defaults
  to `X1_latent`, `X2_latent`, ...

- prefixes:

  Character vector (length K). Item name prefixes per factor. If `NULL`,
  defaults to `X1_item`, `X2_item`, ...

- alpha:

  Numeric scalar or length-K vector. Target Cronbach's alpha per factor
  (default 0.70).

- n_items:

  Integer vector (length K). Number of items per factor (each \>= 2).
  Required unless `scales` is given.

- n_levels:

  Integer vector (length K). Number of Likert categories (default 7).
  Either a scalar K applied to all latents or a length-K vector.

- r_among_outcomes:

  Either a single latent correlation in (-1,1) applied to all pairs, or
  a K x K latent correlation matrix (symmetric, unit diagonal).

- approx_d_between_groups:

  Numeric. Only used for between-groups designs. Either a scalar \\d\\
  applied to all latents or a length-K vector (optionally named): the
  latent mean of every condition after the first, relative to the first.
  Ignored when `latent_means` is given.

- condition_names:

  Character vector of two or more group labels (default
  `c("control", "treatment")`). The first is the reference group.
  Ignored for `"crosssectional"`.

- lv_var:

  Numeric scalar or length-K vector of latent variances (default 1).

- x_var:

  Numeric scalar or length-K vector of item variances (default 1).

- return_continuous:

  Logical. If TRUE, return a list including continuous data and model
  strings.

- reverse_items:

  Optional reverse-keyed items. Either a single whole number `k`, in
  which case `k` randomly chosen items per scale are reverse-keyed, or a
  character vector of item column names (e.g.,
  `c("X1_item2", "X2_item4")`). A reverse-keyed item is scored in the
  opposite direction (`n_levels + 1 - x`), as for negatively worded
  items, so it must be reversed again before computing sum scores.
  Default `NULL` (none).

- latent_means:

  Optional latent means per condition, for full control with more than
  two groups: either a vector with one value per condition (applied to
  every scale) or a matrix with one row per scale and one column per
  condition. Latent SDs are 1, so differences are approximate Cohen's d
  values.

- p_null:

  Probability (0 to 1) that each scale has no difference between
  conditions (its d is set to 0), so that not every exercise contains an
  effect. The key records which scales were affected. Default 0.

- scales:

  Optional character vector of scale presets from
  [`truffle_scale_presets()`](https://ianhussey.github.io/truffle/reference/truffle_scale_presets.md)
  (e.g., `c("PHQ9", "GAD7")`). Presets set `n_items`, `n_levels`,
  `alpha`, item prefixes (e.g., `PHQ9_item1`) and reverse-keyed items,
  unless these arguments are given.

- response_shift:

  Numeric scalar or length-K vector (default 0). Shifts every response
  on a scale, in latent SD units, before discretization, to create floor
  or ceiling effects and skewed responses: e.g., -1.5 makes most
  responses low (as for depression symptoms in a community sample), 1.5
  most responses high. Group differences are kept on the latent scale,
  but a floor or ceiling attenuates them in the observed sum scores; the
  answer key's results give the observed values.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

If `return_continuous = FALSE`:

- `"factorial_between2"`: data frame with `id`, `condition`, and item
  columns.

- `"crosssectional"`: data frame with `id` and item columns.

If `return_continuous = TRUE`:

- `"factorial_between2"`: list with `dat_lik`, `dat_ctrl_cont`,
  `dat_treat_cont`, `item_cols`, `models` (base/ctrl/treat), and
  `d_per_factor`.

- `"crosssectional"`: list with `dat_lik`, `dat_cont`, `item_cols`, and
  `models` (base and means=0).

## Details

Every output carries an answer key in the attribute `"truffle_key"`: the
generating parameters, the item-to-scale map (including which items are
reverse-keyed), and the results for this sample. See
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md).

## Examples

``` r
# Cross-sectional, three factors, scalar r among latents
dat_cs <- truffle_likert(
  study_design = "crosssectional",
  n_items   = c(5, 6, 7),
  alpha     = c(.70, .75, .80),
  r_among_outcomes = 0.3,
  n_per_condition = 500, # total N in cross-sectional mode
  n_levels  = c(10, 7, 7),
  seed = 123
)

# Cross-sectional with a custom latent correlation matrix
R <- matrix(c(
  1,   .4, .2,
  .4,   1, .3,
  .2,  .3, 1
), 3, 3, byrow = TRUE)

dat_cs2 <- truffle_likert(
  study_design = "crosssectional",
  n_items   = c(4, 4, 4),
  alpha     = .75,
  r_among_outcomes = R,
  n_per_condition = 400,
  seed = 42
)

# Three-factor example with a common d applied to all latents
dat <- truffle_likert(
  study_design = "factorial_between2",
  n_items     = c(5, 6, 7),
  alpha       = c(.70, .75, .80),
  factors     = c("X1_latent","X2_latent","X3_latent"),
  prefixes    = c("X1_item","X2_item","X3_item"),
  r_among_outcomes = 0.3,
  approx_d_between_groups = 0.5,
  n_per_condition = 300,
  n_levels    = 5,
  seed = 123
)

# Per-latent d's (named vector, order-independent)
dat2 <- truffle_likert(
  n_items   = c(5, 6, 7),
  alpha     = .75,
  approx_d_between_groups = c(X2_latent = 0.2, X1_latent = 0.5, X3_latent = 0.1),
  seed = 42
)

# Three conditions with unequal group sizes
dat4 <- truffle_likert(n_items = 5, n_per_condition = c(40, 50, 60),
                       condition_names = c("waitlist", "CBT", "ACT"),
                       latent_means = c(0, 0.6, 0.3), seed = 1)
truffle_key(dat4)$results
#>   scale   n n_waitlist mean_waitlist sd_waitlist n_CBT mean_CBT   sd_CBT n_ACT
#> 1    X1 150         40         20.35    4.912308    50    22.84 5.589202    60
#>   mean_ACT   sd_ACT        F df1 df2          p     eta_sq     alpha
#> 1 20.46667 6.416258 2.932649   2 147 0.05637926 0.03836906 0.7577468

# Scales modeled on real questionnaires
dat5 <- truffle_likert(scales = c("PHQ9", "RSES"), n_per_condition = 50,
                       seed = 1)
truffle_key(dat5)$targets
#>   scale    prefix n_items n_levels alpha approx_d
#> 1  PHQ9 PHQ9_item       9        4  0.89      0.5
#> 2  RSES RSES_item      10        4  0.88      0.5

# Reverse-keyed items: one per scale
dat3 <- truffle_likert(n_items = c(5, 5), reverse_items = 1, seed = 42)
truffle_key(dat3)$items
#>        item scale reversed
#> 1  X1_item1    X1    FALSE
#> 2  X1_item2    X1    FALSE
#> 3  X1_item3    X1    FALSE
#> 4  X1_item4    X1     TRUE
#> 5  X1_item5    X1    FALSE
#> 6  X2_item1    X2    FALSE
#> 7  X2_item2    X2    FALSE
#> 8  X2_item3    X2    FALSE
#> 9  X2_item4    X2    FALSE
#> 10 X2_item5    X2     TRUE
```
