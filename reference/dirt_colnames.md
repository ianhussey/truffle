# Ruin Column Names

Intentionally degrade column names so they have to be repaired in
exercises. Three styles are available:

- **subtle** (default): a proportion of names get small corruptions
  while staying mostly recognizable: partial case changes, inserted
  spaces/dots, added or dropped characters, prefixes/suffixes,
  occasional duplicates or reserved names.

- **platform**: names like a survey-platform export, where items become
  numbered questions (`X1_item3` becomes `Q1_3`) and other columns get
  the next question numbers. Students need a codebook, or the
  `name_map`, to know what each column holds.

- **question**: the full question text as the name, e.g.
  `"X1 item 3. How much do you agree with this statement?"` or
  `"What is your age?"`.

The `platform` and `question` styles rename every column except those in
`keep`, and ignore `prop`, `allow_duplicates` and `reserved_prob`.
Styles can be combined by calling the function twice, e.g. `question`
then `subtle`.

## Usage

``` r
dirt_colnames(
  .data,
  prop = 0.25,
  allow_duplicates = TRUE,
  reserved_prob = 0.03,
  style = c("subtle", "platform", "question"),
  keep = "id",
  labels = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data.frame or tibble.

- prop:

  Proportion of column names to corrupt (0 to 1), for the `subtle`
  style. Default 0.25.

- allow_duplicates:

  If TRUE, may introduce duplicate names (default TRUE).

- reserved_prob:

  Small probability to replace a ruined name with a reserved/awkward
  name like "TRUE" or "0 invalid". Default 0.03.

- style:

  One of `"subtle"` (default), `"platform"` or `"question"`.

- keep:

  Character vector of columns that the `platform` and `question` styles
  leave unchanged. Default `"id"`.

- labels:

  Optional named character vector of question texts for the `question`
  style, named by column (e.g., `c(age = "How old are you?")`). Columns
  without a label get a generated one.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

The same data with corrupted column names. Adds attribute `"name_map"`
containing a data.frame with `old` and `new`.

## Examples

``` r
set.seed(1)
dat <- data.frame(
  id = 1:3,
  extroversion_sum_score = c(12, 15, 14),
  agreeableness_sum_score = c(10, 9, 13),
  reaction_time_ms = c(350, 420, 390)
)
bad <- dirt_colnames(dat, prop = 0.6, seed = 123)
attr(bad, "name_map")
#>                       old                    new
#> 1                      id                     id
#> 2  extroversion_sum_score extroversion_sum_score
#> 3 agreeableness_sum_score agreeblenes_sum _score
#> 4        reaction_time_ms       reacti on_tme_ms

items <- data.frame(id = 1:2, age = c(23, 41), X1_item1 = 1:2,
                    X1_item2 = 3:4, X2_item1 = 5:6)
names(dirt_colnames(items, style = "platform"))
#> [1] "id"   "Q1"   "Q2_1" "Q2_2" "Q3_1"
names(dirt_colnames(items, style = "question"))
#> [1] "id"                                                   
#> [2] "What is your age?"                                    
#> [3] "X1 item 1. How much do you agree with this statement?"
#> [4] "X1 item 2. How much do you agree with this statement?"
#> [5] "X2 item 1. How much do you agree with this statement?"
```
