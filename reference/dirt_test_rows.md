# Add Researcher Test Rows

Adds rows like those left behind when researchers test their survey
before data collection: an id such as 0 or 999, every item answered with
the same extreme value, an implausibly short completion time, and a date
before data collection started. Students should spot and remove them.

## Usage

``` r
dirt_test_rows(
  .data,
  n = 3,
  cols = NULL,
  col_pattern = "^X",
  time_col = if ("completion_time" %in% names(.data)) "completion_time" else NULL,
  date_col = if ("date" %in% names(.data)) "date" else NULL,
  position = c("top", "random"),
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- n:

  Number of test rows. Default 3.

- cols:

  Optional item columns; defaults as in
  [`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md).

- col_pattern:

  Regular expression for item columns when `cols` is `NULL` and there is
  no answer key. Default `"^X"`.

- time_col:

  Optional numeric column of completion times, set to 5 to 30 for test
  rows. Default `"completion_time"` if present.

- date_col:

  Optional character or Date column of dates, set to a few days before
  the earliest date. Default `"date"` if present.

- position:

  Where the test rows go: `"top"` (default, as they are usually recorded
  first) or `"random"`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the test rows added. The attribute `"test_rows"` gives
their row numbers.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 10, n_items = 4, seed = 1)
out <- dirt_test_rows(dat, seed = 1)
head(out, 4)
#>     id condition X1_item1 X1_item2 X1_item3 X1_item4
#> 1    0   control        7        7        7        7
#> 2  999   control        1        1        1        1
#> 3 9999   control        3        3        3        3
#> 4    1   control        4        7        6        6
attr(out, "test_rows")
#> [1] 1 2 3
```
