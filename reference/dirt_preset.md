# Apply a Preset Mix of Dirt

Applies a sensible chain of `dirt_` functions, in a safe order, at one
of three levels of difficulty. Each level adds to the one before:

- `"easy"`:

  messy demographics, impossible values, messy missing codes, exact
  duplicates, and subtly ruined column names.

- `"medium"`:

  plus a completion time with mixed formats, mixed date formats,
  inconsistent condition labels, near-duplicates, careless responders
  with attention and manipulation checks, and dirt drawn at random per
  dataset (gender coding, typos, missing codes, date formats).

- `"hard"`:

  plus missing data not at random, ambiguous and out-of-window dates,
  partial duplicates, researcher test rows, condition and gender merged
  into one column, and Likert responses as text labels.

Item columns are taken from the answer key, so custom scale names work.

## Usage

``` r
dirt_preset(.data, difficulty = c("easy", "medium", "hard"), seed = NULL)
```

## Arguments

- .data:

  A data frame from
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  or
  [`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md),
  usually with
  [`truffle_demographics()`](https://ianhussey.github.io/truffle/reference/truffle_demographics.md)
  added, or from
  [`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md).

- difficulty:

  One of `"easy"`, `"medium"` or `"hard"`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

The dirty data frame. Its attribute `"dirt_preset"` holds the
difficulty, and
[`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)
returns the records of each step. The attribute `"solution"` holds the
ideally cleaned data to compare a student's work with (see
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)):
the clean values, without careless responders and participants who
failed a check (their ids are in its attribute `"excluded_ids"`), with
values that cannot be recovered (impossible values, missing-value codes)
as `NA`, and without the check columns.

## Details

Trial-level reaction-time data from
[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)
get dirt that suits them instead: impossible reaction times and
missing-value codes, exact duplicated trials, and messy column names
(`"easy"`); plus reaction times as text with units (some in seconds),
accuracy coded as words for some participants, inconsistent condition
labels and near-duplicated trials (`"medium"`); plus a pilot participant
left in the data and reaction times recorded in seconds for a whole
participant (`"hard"`). Error trials and implausibly fast or slow trials
are left as they are: excluding them is part of the analysis, not the
cleaning. File-level dirt (header rows, survey-platform exports,
encodings) is added when writing, e.g. by
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
or
[`write_dirty()`](https://ianhussey.github.io/truffle/reference/write_dirty.md).

## Examples

``` r
dat <- truffle_likert(n_per_condition = 30, n_items = 5, seed = 1) |>
  truffle_demographics()
messy <- dirt_preset(dat, "medium", seed = 1)
head(messy)
#>   id age gender condition (1) X1_item1 attention_check_2 ~X1 item2  (1)
#> 1  1  36      2       ocntrol        4                 2              6
#> 2  2  22      2       control       77                 2              4
#> 3  3  19      2       control        3                 2              5
#> 4  4  38      1       control        6                 2              4
#> 5  4  38      1       control        6                 2              4
#> 6  5  22     2        control        4                 2              2
#>   attention_check_1 X1_item3 X1_item4 X1_item5 CompletionTime
#> 1                 3        7        4        4     495,000 ms
#> 2                 3        5        6        6     642,000 ms
#> 3                 3        5        6        4     466,000 ms
#> 4                 3        5        5        4   1,096,000 ms
#> 5                 3        5        5        4   1,096,000 ms
#> 6                 3        3        6        4     676,000 ms
#>                        date manipulation_check
#> 1 2024-10-19T20:00:52-05:00            control
#> 2                31.01.2025          treatment
#> 3                12.11.2022            control
#> 4      2024-12-10T09:45:41Z            control
#> 5      2024-12-10T09:45:41Z            control
#> 6 2024-01-03T23:52:52+01:00            control
names(dirt_log(messy))
#> [1] "name_map"         "duplicates"       "true_dates"       "date_formats"    
#> [5] "careless"         "checks"           "demographics"     "missing_codes"   
#> [9] "impossible_kinds"
```
