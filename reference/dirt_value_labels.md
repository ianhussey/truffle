# Replace Likert Numbers with Text Labels

Writes item responses as their response-option labels (e.g.,
`"Strongly agree"`), as many survey platforms export them. Students must
recode the text to numbers in the right order before scoring. Optionally
some labels are written inconsistently (case, spacing).

## Usage

``` r
dirt_value_labels(
  .data,
  cols = NULL,
  col_pattern = "^X",
  labels = NULL,
  p_inconsistent = 0,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- cols:

  Optional item columns. If `NULL`, the items in the answer key from
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  are used, or else columns matching `col_pattern`.

- col_pattern:

  Regular expression for item columns when `cols` is `NULL` and there is
  no answer key. Default `"^X"`.

- labels:

  Optional character vector of labels, from lowest to highest, used for
  every column. If `NULL`, agreement labels are chosen to fit each
  column's number of response options (4, 5 or 7; other lengths label
  only the end points, e.g. `"1 (Strongly disagree)"`).

- p_inconsistent:

  Proportion of labels written inconsistently. Default 0.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the item columns as character labels. Values outside the
label range (e.g., impossible values) are kept as numbers in text. The
attribute `"value_labels"` lists the labels used per column.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 5, n_items = 3, n_levels = 5, seed = 1)
dirt_value_labels(dat)
#>    id condition                   X1_item1                   X1_item2
#> 1   1   control                   Disagree                   Disagree
#> 2   2   control Neither agree nor disagree                      Agree
#> 3   3   control                   Disagree                      Agree
#> 4   4   control                      Agree                      Agree
#> 5   5   control                      Agree Neither agree nor disagree
#> 6   6 treatment                      Agree                      Agree
#> 7   7 treatment                      Agree                      Agree
#> 8   8 treatment                      Agree Neither agree nor disagree
#> 9   9 treatment                      Agree          Strongly disagree
#> 10 10 treatment                      Agree                      Agree
#>                      X1_item3
#> 1                       Agree
#> 2                       Agree
#> 3                    Disagree
#> 4           Strongly disagree
#> 5                       Agree
#> 6                       Agree
#> 7  Neither agree nor disagree
#> 8                    Disagree
#> 9  Neither agree nor disagree
#> 10                      Agree
```
