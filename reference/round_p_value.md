# Format p-values in APA style

Produces APA-style formatted p-values with a flexible number of
decimals. Always removes the leading zero before the decimal separator.

## Usage

``` r
round_p_value(p, digits = 3, decimal_separator = ".", alpha = 0.05)
```

## Arguments

- p:

  Numeric vector of p-values.

- digits:

  Integer. Number of decimal places to display (default = 3). The
  lower-bound threshold is set at 10^(-digits), e.g. with `digits = 3`,
  values smaller than .001 are reported as `< .001`.

- decimal_separator:

  Character. Decimal separator to use (default = "."). Use `","` for
  locales that prefer a comma.

- alpha:

  Numeric or `NULL`. Significance threshold that rounding must not cross
  (default = .05). When rounding to `digits` would put a value on the
  other side of `alpha` (e.g. `.0499` → `.050`), extra decimal places
  are added until it no longer does (`.0499`). Use `NULL` to disable.

## Value

A character vector of formatted p-values.

## Details

- Leading zeros before the decimal separator are always removed (e.g.,
  `0.023` → `.023`).

- Values are rounded half up (e.g., `.0445` → `.045`), with a small
  tolerance so that floating-point representation error does not flip
  the result (`0.1235` is stored as `0.12349999...` but is rounded to
  `.124`). This follows the same approach as `roundwork::round_up()`.
  Because rounding can move a value across a significance threshold,
  extra digits are shown where needed to keep it on the correct side of
  `alpha`.

- Values below the reporting threshold are displayed as `< .00X`
  depending on `digits`.

- Values that would round to 1 (including exactly 1) are displayed as
  `> .999` depending on `digits`, so a p-value is never reported as 1.

- Values outside \[0, 1\] are an error.

- `NA` inputs are returned as `NA_character_`.

## Examples

``` r
round_p_value(c(0.023, 0.0004, 0.5))
#> [1] ".023"   "< .001" ".500"  
round_p_value(c(0.023, 0.00004, 0.5), digits = 4)
#> [1] ".0230"   "< .0001" ".5000"  
round_p_value(0.023, digits = 3, decimal_separator = ",")
#> [1] ",023"
round_p_value(c(0.0499, 0.04996, 0.0501))
#> [1] ".0499"  ".04996" ".050"  
round_p_value(0.0499, alpha = NULL)
#> [1] ".050"
round_p_value(c(0.9994, 0.9996, 1))
#> [1] ".999"   "> .999" "> .999"
```
