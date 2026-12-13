# Validate that all columns are numeric and integer-like

Aborts with a clear message if any column is non-numeric or contains
non-integer values (excluding `NA`).

## Usage

``` r
.check_numeric_integer_like(df, context = "Likert items")
```

## Arguments

- df:

  A data frame/tibble of item columns.

- context:

  Character label used in error messages (e.g., "scoring step").

## Value

Invisibly returns `NULL`; called for its side effects (validation).
