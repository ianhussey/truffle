# Compute Sum Scores by Scale

This function computes participant-level sum scores for each scale and
appends them to the data. It can handle missingness and optional
prorating.

## Usage

``` r
truffle_sum_scores_by_scale(
  .data,
  cols = NULL,
  id_regex = "^(X\\d+)",
  suffix = "_sum",
  na_rm = TRUE,
  min_non_missing = 1,
  prorate = TRUE,
  add_counts = FALSE,
  count_suffix = "_n"
)
```

## Arguments

- .data:

  A data.frame containing item-level data.

- cols:

  Optional character vector of item columns to score. By default, all
  items in the answer key, or all columns matching `id_regex` when there
  is no key.

- id_regex:

  A regular expression with a capturing group for the scale ID (default:
  "^(X\d+)"). Used when there is no answer key or `cols` is given.

- suffix:

  A suffix for the resulting sum-score column names (default: "\_sum").

- na_rm:

  Logical; ignore NAs when summing (default TRUE).

- min_non_missing:

  Integer; minimum answered items required per scale (default 1).

- prorate:

  Logical; if TRUE, prorate sums by k/answered (default TRUE).

- add_counts:

  Logical; if TRUE, also append counts of non-missing items per scale.

- count_suffix:

  Suffix for the count columns (default "\_n").

## Value

A data.frame equal to `.data` with sum-score columns (and optionally
count columns) appended at the end.

## Details

Items and scales are taken from the answer key that the `truffle_`
generators attach (see
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)),
so custom item names are handled and reverse-keyed items are reversed
before summing. For pre-post data, each time point gets its own sum
score (e.g., `X1_pre_sum`). If the data have no key (e.g., after reading
them from a file), or `cols` is given, scales are found from the column
names with `id_regex` (e.g., `X1_item1`, `X1_item2` belong to scale
`X1`) and no items are reversed.

This is a quick helper for instructors: it does not clean impossible
values, and it reverses items only when the answer key says so. To score
data the way a student should (one scale at a time, with cleaning,
reverse-scoring and diagnostics), use
[`snuffle_sum_scores()`](https://ianhussey.github.io/truffle/reference/snuffle_sum_scores.md).
The two agree on complete, clean, correctly keyed data.

## See also

[`snuffle_sum_scores()`](https://ianhussey.github.io/truffle/reference/snuffle_sum_scores.md)

## Examples

``` r
dat <- data.frame(
  id = 1:3,
  X1_item1 = c(1, 2, 3),
  X1_item2 = c(2, NA, 4),
  X2_item1 = c(5, 4, 3),
  X2_item2 = c(4, 4, 2)
)
truffle_sum_scores_by_scale(dat)
#>   id X1_item1 X1_item2 X2_item1 X2_item2 X1_sum X2_sum
#> 1  1        1        2        5        4      3      9
#> 2  2        2       NA        4        4      4      8
#> 3  3        3        4        3        2      7      5

# Without prorating, and with counts of answered items
truffle_sum_scores_by_scale(dat, prorate = FALSE, add_counts = TRUE)
#>   id X1_item1 X1_item2 X2_item1 X2_item2 X1_sum X2_sum X1_n X2_n
#> 1  1        1        2        5        4      3      9    2    2
#> 2  2        2       NA        4        4      2      8    1    2
#> 3  3        3        4        3        2      7      5    2    2

# With an answer key: custom item names and a reverse-keyed item
gen <- truffle_likert(n_per_condition = 20, n_items = c(3, 3),
                      prefixes = c("anx", "dep"), reverse_items = 1,
                      seed = 1)
head(truffle_sum_scores_by_scale(gen))
#>   id condition anx1 anx2 anx3 dep1 dep2 dep3 anx_sum dep_sum
#> 1  1   control    5    5    4    7    4    4      12      15
#> 2  2   control    4    5    4    4    4    4      13      12
#> 3  3   control    5    4    5    5    6    5      12      14
#> 4  4   control    2    2    5    4    2    4      13      10
#> 5  5   control    4    5    3    3    5    5      12      11
#> 6  6   control    5    4    3    5    5    1      10      17
```
