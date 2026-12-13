# Add a Free-Text Comments Column

Adds a column of free-text comments of the kind participants leave at
the end of a survey: many empty, some short, some with commas, quotes,
line breaks or accented characters that break naive CSV reading and need
consistent encoding.

## Usage

``` r
dirt_free_text(.data, col = "comments", p_empty = 0.6, seed = NULL)
```

## Arguments

- .data:

  A data frame.

- col:

  Name of the new column. Default `"comments"`.

- p_empty:

  Proportion of empty comments. Default 0.6.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the new character column.

## Examples

``` r
dat <- data.frame(id = 1:8)
dirt_free_text(dat, p_empty = 0.2, seed = 1)
#>   id                                           comments
#> 1  1                                            Thanks!
#> 2  2 I wasn't sure what "often" meant in the questions.
#> 3  3                                               none
#> 4  4                                                N/A
#> 5  5                I answered randomly on a few, sorry
#> 6  6                           Merci, très intéressant!
#> 7  7                                                  -
#> 8  8                                                  .
```
