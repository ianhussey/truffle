# Check Generated Data

Checks a dataset by computing, per scale, the sum-score Cohen's *d*
between the two groups in `condition` (or eta squared with more than two
groups), the correlation matrix among scale sum scores, Cronbach's
alpha, and item-level histograms (by condition where there is one).

## Usage

``` r
truffle_check(.data, id_regex = "^(X\\d+)")
```

## Arguments

- .data:

  A data frame of item-level Likert data. If it has a `condition`
  column, that column must have two or more groups. Optional columns
  `id`, `age`, `gender` are ignored.

- id_regex:

  Regular expression with one capturing group for the scale label, used
  when `.data` has no answer key (default `"^(X\d+)"`, matching
  `X1_item1`, `X2_item3`, ...).

## Value

A list with:

- `cohens_d`:

  Named numeric vector: Cohen's *d* per scale sum score (group 2 minus
  group 1), or `NULL` without a `condition` column or with more than two
  groups.

- `eta_sq`:

  With more than two groups: eta squared per scale from a one-way ANOVA;
  otherwise `NULL`.

- `r`:

  Correlation matrix among scale sum scores.

- `alpha`:

  Named numeric vector: Cronbach's alpha per scale.

- `item_histograms`:

  A ggplot object with histograms faceted by item (and condition), or
  `NULL` (with a message) if the ggplot2 package is not installed.

## Details

Scales and items are taken from the answer key that
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
attaches (see
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)),
so custom item prefixes and reverse-keyed items are handled correctly.
If the data have no key (e.g., after reading them from a file), scales
are found from the column names with `id_regex`; in that case
reverse-keyed items must be reversed first.

## Examples

``` r
dat <- truffle_likert(
  n_items = c(4, 4),
  alpha = .80,
  factors = c("X1_latent", "X2_latent"),
  prefixes = c("X1_item", "X2_item"),
  approx_d_between_groups = 0.5,
  n_per_condition = 50,
  n_levels = 5,
  seed = 1
)
out <- truffle_check(dat)
out$cohens_d
#>   X1   X2 
#> 0.24 0.17 
out$r
#>      X1   X2
#> X1 1.00 0.19
#> X2 0.19 1.00
out$alpha
#>   X1   X2 
#> 0.80 0.78 
if (requireNamespace("ggplot2", quietly = TRUE)) out$item_histograms


# Cross-sectional data with custom scale names
cs <- truffle_likert(study_design = "crosssectional", n_items = c(4, 4),
                     prefixes = c("anxiety_item", "mood_item"),
                     n_per_condition = 100, seed = 1)
truffle_check(cs)$r
#>         anxiety mood
#> anxiety    1.00 0.13
#> mood       0.13 1.00
```
