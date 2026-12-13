# Clean impossible values by setting them to NA

Clean impossible values by setting them to NA

## Usage

``` r
.clean_impossible(.data, vars, min, max)
```

## Arguments

- .data:

  A data frame or tibble.

- vars:

  Character vector of columns to clean.

- min, max:

  Integer-like bounds (inclusive).

## Value

The input data with selected columns cleaned (out-of-range values set to
`NA_real_`).

## Details

Validates that all selected columns are numeric and integer-like.
