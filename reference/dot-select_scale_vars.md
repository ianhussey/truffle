# Select scale variables by prefix or regex

Select scale variables by prefix or regex

## Usage

``` r
.select_scale_vars(.data, id, regex = FALSE)
```

## Arguments

- .data:

  A data frame or tibble.

- id:

  Character; prefix (default) or regex pattern for selecting columns.

- regex:

  Logical; if `TRUE`, treat `id` as a regex pattern; otherwise as a
  prefix.

## Value

A character vector of matching column names.

## Details

Aborts if no columns match.
