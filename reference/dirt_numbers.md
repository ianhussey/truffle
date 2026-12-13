# Format Numeric Columns as Messy Text

Converts numeric columns (e.g., reaction times in milliseconds) to
character, with thousands separators and a unit (e.g., `"1,234 ms"`).
Optionally, some entries are written differently from the rest, as
happens when values are typed by hand:

- **mixed formats** (`p_mixed`): no thousands separator, a space as
  separator, a different spelling of the unit, no unit, or, for
  milliseconds, the value in seconds (`"1.23 s"`);

- **approximate values** (`p_approx`): `"approx 1200"`, `"~1200"`,
  `"c. 1200"`, `"1200?"`;

- **ranges** (`p_range`): `"1200-1300"`, `"1200 to 1300"`.

`NA` stays `NA`.

## Usage

``` r
dirt_numbers(
  .data,
  cols,
  big_mark = ",",
  decimal_mark = ".",
  unit = " ms",
  p_mixed = 0,
  p_approx = 0,
  p_range = 0,
  alt_units = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- cols:

  Character vector of numeric columns to format.

- big_mark:

  Thousands separator (default `","`).

- decimal_mark:

  Decimal mark (default `"."`), used for values in seconds.

- unit:

  Suffix to append (default `" ms"`).

- p_mixed:

  Proportion of entries per column written in a different format.
  Default 0.

- p_approx:

  Proportion of entries per column written as approximate values.
  Default 0.

- p_range:

  Proportion of entries per column written as a range around the value.
  Default 0.

- alt_units:

  Character vector of other spellings of the unit, used for mixed
  formats. If `NULL` (default), spellings are chosen for `"ms"` and
  `"s"`, and otherwise the unit without its leading space is used.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame with the specified columns converted to character.

## Examples

``` r
dat <- data.frame(id = 1:3, rt = c(512, 1234, 23456))
dirt_numbers(dat, cols = "rt")
#>   id        rt
#> 1  1    512 ms
#> 2  2  1,234 ms
#> 3  3 23,456 ms

# European-style separators and a different unit
dirt_numbers(dat, cols = "rt", big_mark = ".", unit = "ms")
#> Warning: There was 1 warning in `dplyr::mutate()`.
#> ℹ In argument: `dplyr::across(.cols = tidyselect::all_of(cols), .fns =
#>   dirty_column)`.
#> Caused by warning in `prettyNum()`:
#> ! 'big.mark' and 'decimal.mark' are both '.', which could be confusing
#>   id       rt
#> 1  1    512ms
#> 2  2  1.234ms
#> 3  3 23.456ms

# Hand-typed values: mixed formats, approximations and ranges
dat <- data.frame(id = 1:12, rt = round(stats::rlnorm(12, 7, 0.4)))
dirt_numbers(dat, cols = "rt", p_mixed = 0.3, p_approx = 0.1,
             p_range = 0.1, seed = 1)
#>    id             rt
#> 1   1         922 ms
#> 2   2      about 850
#> 3   3       1,467 ms
#> 4   4       1 738 ms
#> 5   5 1600 - 1800 ms
#> 6   6         924 ms
#> 7   7     1,800 msec
#> 8   8         981 ms
#> 9   9       2,215 MS
#> 10 10       1,372 ms
#> 11 11         915 ms
#> 12 12         786 ms
```
