# Flag impossible values (outside the bounds \[min, max\]) for selected items

Flag impossible values (outside the bounds \[min, max\]) for selected
items

## Usage

``` r
.flag_impossible(.data, vars, min, max)
```

## Arguments

- .data:

  A data frame or tibble.

- vars:

  Character vector of column names to check.

- min, max:

  Integer-like bounds (inclusive).

## Value

A list with two elements:

- n_imp:

  Integer vector: row-wise count of impossible values.

- imp_items:

  Character vector: row-wise comma-separated names with impossible
  values.

## Details

Validates that all columns are numeric and integer-like.
