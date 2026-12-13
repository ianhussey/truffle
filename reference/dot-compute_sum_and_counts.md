# Compute row-wise sum scores and non-missing counts

Compute row-wise sum scores and non-missing counts

## Usage

``` r
.compute_sum_and_counts(.data, vars, sum_name, n_name, items_name)
```

## Arguments

- .data:

  A data frame or tibble.

- vars:

  Character vector of item columns to score.

- sum_name, n_name, items_name:

  Character names for new columns: sum score, non-missing count, and
  item list.

## Value

The input data with three new columns: `n_name` (non-missing count),
`sum_name` (sum over available items; `NA` if count==0), and
`items_name` (comma-separated list of `vars`).

## Details

Validates numeric and integer-like; returns `NA` (not `NaN`) when all
items are missing.
