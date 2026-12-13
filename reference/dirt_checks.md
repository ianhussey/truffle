# Add Attention and Manipulation Checks

Adds attention-check items and a manipulation-check question, with some
participants failing them, so that students have to apply exclusion
criteria. Participants marked as careless by
[`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md)
fail them much more often than others, so excluding those who fail
recovers the effect.

## Usage

``` r
dirt_checks(
  .data,
  n_attention = 2,
  manipulation = "condition" %in% names(.data),
  p_fail = 0.03,
  p_fail_careless = 0.8,
  cols = NULL,
  col_pattern = "^X",
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- n_attention:

  Number of attention-check items. Default 2.

- manipulation:

  Logical. Add a manipulation check? Requires a `condition` column.
  Default `TRUE` when there is one.

- p_fail:

  Probability that an attentive participant fails each check. Default
  0.03.

- p_fail_careless:

  Probability that a careless participant (from the `"careless"`
  attribute set by
  [`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md))
  fails each check. Default 0.8.

- cols:

  Optional character vector of item columns among which the attention
  checks are placed. Defaults as in
  [`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md).

- col_pattern:

  Regular expression for item columns when `cols` is `NULL` and there is
  no answer key. Default `"^X"`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the check columns added. The attribute `"checks"` is a list
with `attention` (a data frame of each check column and its instructed
value) and `failed` (a logical vector, one per row: did the participant
fail at least one check?).

## Details

- **Attention checks** are instructed-response items ("For this item,
  please select 2"), placed among the item columns and named
  `attention_check_1`, `attention_check_2`, ... A participant passes if
  the response equals the instructed value.

- **Manipulation check** (between-groups data only): a column
  `manipulation_check` with the condition the participant reports having
  been in. A participant passes if it matches `condition`.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 100, n_items = 6, seed = 1) |>
  dirt_careless(prop = 0.15, types = "midpoint",
                by_condition = c(treatment = 1, control = 0), seed = 1) |>
  dirt_checks(seed = 1)
attr(dat, "checks")$attention
#>              column instructed
#> 1 attention_check_1          1
#> 2 attention_check_2          5
table(failed = attr(dat, "checks")$failed)
#> failed
#> FALSE  TRUE 
#>   163    37 

# excluding participants who fail any check recovers the effect
instructed <- attr(dat, "checks")$attention$instructed
passed <- dat$attention_check_1 == instructed[1] &
  dat$attention_check_2 == instructed[2] &
  dat$manipulation_check == dat$condition
truffle_check(dat)$cohens_d
#>   X1 
#> 0.17 
truffle_check(dat[passed, ])$cohens_d
#>   X1 
#> 0.26 
```
