# Score Likert-style items with cleaning, optional reverse-scoring, and diagnostics

Cleans out-of-range values to `NA`, optionally reverse-scores a subset
of items, and computes row-wise **sum scores** and **non-missing item
counts**, implicitly imputing missing data from each participant's mean.
Also returns diagnostics about impossible values observed in the raw
data.

## Usage

``` r
snuffle_sum_scores(
  .data,
  scale_identifier,
  min,
  max,
  impute = FALSE,
  id_col = NULL,
  regex = FALSE,
  output_prefix = NULL,
  reverse = NULL,
  reverse_regex = FALSE
)
```

## Arguments

- .data:

  A data frame or tibble of responses.

- scale_identifier:

  Character; prefix or regex used to select item columns (see `regex`).

- min, max:

  Integer-like lower/upper bounds (inclusive) for valid responses.

- impute:

  Logical; if `TRUE`, impute sum scores using participant's mean score.
  If `FALSE`, only participants without complete and possible data have
  sum score = `NA`.

- id_col:

  Optional character: name of a unique identifier column to check for
  duplicates.

- regex:

  Logical; if `TRUE`, treat `scale_identifier` as a regex; otherwise as
  a prefix.

- output_prefix:

  Optional character used to name derived columns. Defaults to
  `scale_identifier`.

- reverse:

  Optional character vector of item names to reverse, or a regex pattern
  when `reverse_regex = TRUE`.

- reverse_regex:

  Logical; if `TRUE`, interpret `reverse` as a regex over selected
  items.

## Value

A tibble containing the original data plus:

- `<prefix>sumscore` — sum score over available items (`NA` if all
  missing)

- `<prefix>complete_data` — are all items per row non-missing and
  possible

- `<prefix>nonmissing_n` — count of non-missing items per row.

- `<prefix>impossible_n` — row-wise count of impossible values observed
  before cleaning.

- `<prefix>impossible_items` — row-wise comma-separated list of items
  with impossible values.

- `<prefix>items` — comma-separated list of items included.

- `<prefix>items_reversed` — comma-separated list of reversed items
  (constant per row).

## Details

**Processing order:** diagnostics on raw data → clean impossible values
→ reverse-score → compute sums and counts → attach diagnostics. All
selected items must be numeric and integer-like. A single common
`[min, max]` is assumed across all selected items. If `id_col` is
supplied, the function aborts on duplicate IDs.

**Which scoring function to use:** `snuffle_sum_scores()` is the one for
students: it scores one scale at a time, cleans impossible values,
reverses items and reports diagnostics.
[`truffle_sum_scores_by_scale()`](https://ianhussey.github.io/truffle/reference/truffle_sum_scores_by_scale.md)
is a quick helper for instructors that scores every scale found from the
column names at once, with no cleaning or reversing, and prorates
partial responses. The two agree on complete, clean, correctly keyed
data.

## See also

[`truffle_sum_scores_by_scale()`](https://ianhussey.github.io/truffle/reference/truffle_sum_scores_by_scale.md),
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)

## Examples

``` r
dat <- tibble::tibble(
  id = 1:3,
  bfi_1 = c(1, 2, 6),  # 6 is invalid -> NA
  bfi_2 = c(3, NA, 4),
  bfi_3 = c(5, 4, 2)
)

snuffle_sum_scores(dat, "bfi_", min = 1, max = 5, id_col = "id")
#> # A tibble: 3 × 11
#>      id bfi_1 bfi_2 bfi_3 bfi_sumscore bfi_complete_data bfi_nonmissing_n
#>   <int> <dbl> <dbl> <dbl>        <dbl> <lgl>                        <dbl>
#> 1     1     1     3     5            9 TRUE                             3
#> 2     2     2    NA     4           NA FALSE                            2
#> 3     3    NA     4     2           NA FALSE                            2
#> # ℹ 4 more variables: bfi_impossible_n <dbl>, bfi_impossible_items <chr>,
#> #   bfi_items <chr>, bfi_items_reversed <chr>
```
