# Add Impossible Values to Data

Replaces a proportion of entries in item columns with values outside the
response scale, to simulate data-entry errors or invalid responses.

## Usage

``` r
dirt_impossible_values(
  .data,
  prop = 0.03,
  replacement_value = 99L,
  cols = NULL,
  col_pattern = "^X",
  n_levels = NULL,
  by_condition = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- prop:

  Numeric in \\\[0,1\]\\. Probability that each cell is replaced
  (default: 0.03).

- replacement_value:

  A value, or a vector of values to sample from (default: 99), or
  `"random"` to draw 2 or 3 kinds of impossible value per dataset from:
  0, -1, `n_levels + 1`, a doubled key press (`n_levels * 11`), a half
  value (e.g. 3.5), 99 and 999. `"random"` uses `n_levels`, or each
  column's observed maximum. Ignored when `n_levels` is given without
  `"random"`.

- cols:

  Optional character vector of columns to modify. If `NULL` (default),
  columns matching `col_pattern` are used.

- col_pattern:

  Regular expression selecting columns when `cols` is `NULL` (default
  `"^X"`, columns whose names start with `"X"`).

- n_levels:

  Optional number of response options: a single number for all columns,
  or a vector named by column. When given, replacement values are drawn
  from `0`, `n_levels + 1` and `n_levels * 11` for each column.

- by_condition:

  Optional named numeric vector of relative weights per condition, e.g.
  `c(control = 1, treatment = 3)`, so impossible values are more common
  in some conditions. If left in, they then shift the group difference
  rather than only adding noise. Requires a `condition` column.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with a random proportion of values in the selected columns
replaced by impossible values.

## Details

The replacement values can be:

- a single value for every column (`replacement_value = 99`);

- a pool of values sampled per cell (`replacement_value = c(0, 8, 99)`);

- derived from each column's number of response options (`n_levels`):
  `0` (below the scale), `n_levels + 1` (just above it) and a doubled
  key press (`77` on a 7-point scale). Values just outside the range
  look plausible and are easy to miss, so they shift means if not
  cleaned.

## Examples

``` r
set.seed(123)
df <- data.frame(
  id = 1:5,
  X1 = sample(1:5, 5, replace = TRUE),
  X2 = sample(1:5, 5, replace = TRUE)
)
dirt_impossible_values(df, prop = 0.2, replacement_value = 99)
#>   id X1 X2
#> 1  1  3  5
#> 2  2 99  4
#> 3  3  2  1
#> 4  4  2  2
#> 5  5  3  3

# A pool of values, and values derived from the scale length
dirt_impossible_values(df, prop = 0.3, replacement_value = c(0, 6, 99), seed = 1)
#>   id X1 X2
#> 1  1  0  5
#> 2  2  3  4
#> 3  3  2  0
#> 4  4  2  0
#> 5  5 99  0
dirt_impossible_values(df, prop = 0.3, n_levels = 5, seed = 1)
#>   id X1 X2
#> 1  1  0  5
#> 2  2  3  4
#> 3  3  2  0
#> 4  4  2  0
#> 5  5 55  0
df$condition <- c("control", "control", "treatment", "treatment", "treatment")
dirt_impossible_values(df, prop = 0.3, n_levels = 5,
                       by_condition = c(control = 0, treatment = 1), seed = 1)
#>   id X1 X2 condition
#> 1  1  3  5   control
#> 2  2  3  4   control
#> 3  3  2  1 treatment
#> 4  4  2 55 treatment
#> 5  5  0  0 treatment
dirt_impossible_values(df, prop = 0.3, cols = "X2",
                       n_levels = c(X2 = 5), seed = 1)
#>   id X1 X2 condition
#> 1  1  3  0   control
#> 2  2  3  4   control
#> 3  3  2  1 treatment
#> 4  4  2  2 treatment
#> 5  5  3 55 treatment
```
