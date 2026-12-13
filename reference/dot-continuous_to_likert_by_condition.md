# Discretize Continuous Data into Likert Scales by Condition

This function converts continuous variables into Likert-style ordinal
data while preserving mean differences between experimental conditions.
Shared cutpoints are applied across groups to ensure comparability.

## Usage

``` r
.continuous_to_likert_by_condition(
  .data,
  n_levels = 7,
  labels = NULL,
  ordered = TRUE,
  method = c("per_column", "fixed"),
  mu_ref = 0,
  sd_ref = 1
)
```

## Arguments

- .data:

  A data frame or matrix of continuous variables (e.g., from
  [`lavaan::simulateData`](https://rdrr.io/pkg/lavaan/man/simulateData.html)).

- n_levels:

  Integer or vector specifying the number of Likert levels per column
  (default = 7).

- labels:

  Either `NULL`, a character vector of category labels of length equal
  to `n_levels`, or a list of such vectors (one per column).

- ordered:

  Logical; whether the output should be returned as ordered factors
  (default = TRUE).

- method:

  Character; either `"per_column"` (z-standardize each column
  separately) or `"fixed"` (apply fixed reference `mu_ref`, `sd_ref`).
  Default is `"per_column"`.

- mu_ref:

  Numeric; the mean used for fixed standardization (default = 0).

- sd_ref:

  Numeric; the standard deviation used for fixed standardization
  (default = 1).

## Value

A data frame with discretized Likert-style variables.

## Details

When `method = "per_column"`, each variable is standardized within
columns before discretization. This removes mean differences across
groups. When `method = "fixed"`, a shared reference mean and standard
deviation are used, preserving mean shifts across groups.
