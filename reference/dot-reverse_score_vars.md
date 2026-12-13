# Reverse-score selected variables

Reverse-score selected variables

## Usage

``` r
.reverse_score_vars(.data, vars_to_reverse, min, max)
```

## Arguments

- .data:

  A data frame or tibble.

- vars_to_reverse:

  Character vector of column names to reverse.

- min, max:

  Integer-like bounds (inclusive).

## Value

The data with `vars_to_reverse` reverse-scored as `(min + max) - x`.

## Details

If `vars_to_reverse` is empty, returns `.data` unchanged. Validates
numeric and integer-like.
