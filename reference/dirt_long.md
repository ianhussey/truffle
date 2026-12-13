# Deliver Item Responses in Long Format

Reshapes item columns to long format, one row per participant and item,
as some platforms and lab software export them. Students must reshape
the data to wide format (e.g., with
[`tidyr::pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html))
before scoring.

## Usage

``` r
dirt_long(
  .data,
  cols = NULL,
  col_pattern = "^X",
  names_to = "item",
  values_to = "response",
  shuffle = FALSE,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- cols:

  Optional item columns; defaults as in
  [`dirt_value_labels()`](https://ianhussey.github.io/truffle/reference/dirt_value_labels.md).

- col_pattern:

  Regular expression for item columns when `cols` is `NULL` and there is
  no answer key. Default `"^X"`.

- names_to, values_to:

  Names of the new item-name and response columns. Defaults `"item"` and
  `"response"`.

- shuffle:

  Logical. Shuffle the row order, as when responses are logged in the
  order they were given? Default `FALSE`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame in long format: all non-item columns, then `names_to` and
`values_to`. Attributes of `.data` (such as the answer key) are kept.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 3, n_items = 3, seed = 1)
dirt_long(dat)
#> # A tibble: 18 × 4
#>       id condition item     response
#>    <int> <chr>     <chr>       <int>
#>  1     1 control   X1_item1        4
#>  2     1 control   X1_item2        6
#>  3     1 control   X1_item3        5
#>  4     2 control   X1_item1        5
#>  5     2 control   X1_item2        5
#>  6     2 control   X1_item3        5
#>  7     3 control   X1_item1        3
#>  8     3 control   X1_item2        3
#>  9     3 control   X1_item3        4
#> 10     4 treatment X1_item1        4
#> 11     4 treatment X1_item2        3
#> 12     4 treatment X1_item3        4
#> 13     5 treatment X1_item1        6
#> 14     5 treatment X1_item2        2
#> 15     5 treatment X1_item3        4
#> 16     6 treatment X1_item1        6
#> 17     6 treatment X1_item2        7
#> 18     6 treatment X1_item3        6
```
