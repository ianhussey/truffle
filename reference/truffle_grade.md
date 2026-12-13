# Grade a Cleaned Dataset Against the Solution

Compares a student's cleaned data with the ideally cleaned data (the
`solution` of
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md),
or the attribute `"solution"` added by
[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md))
and reports what differs: participants that are missing or should have
been excluded, duplicated ids, missing and extra columns, cell values
that differ, and how far the main results (from the answer key's scales)
are from the correct ones.

## Usage

``` r
truffle_grade(submission, solution, id = "id", tolerance = 1e-06)
```

## Arguments

- submission:

  The student's cleaned data frame.

- solution:

  The ideally cleaned data frame, or a list from
  [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
  (its `solution` is used).

- id:

  Name of the participant id column, or several columns that together
  identify a row. Default `"id"`, with `"trial"` added when the solution
  has several rows per id and a `trial` column.

- tolerance:

  Numeric tolerance for comparing numbers. Default `1e-6`.

## Value

An object of class `"truffle_grade"`: a list with `rows` (counts and the
missing, extra and duplicated ids), `columns` (missing and extra
columns), `cells` (one row per shared column: cells compared, matching,
set to `NA`, filled where the solution has `NA`, and wrong) and
`results` (the solution's and the submission's results per scale, when
the solution has an answer key and the item columns are present; for
reaction-time data, the effect on correct trials between 150 and 2500
ms). Its print method gives a short report.

## Details

Columns are matched by name, so rename them to the intended names first
(see the exercise's codebook). Rows are matched by `id`, or by `id` and
`trial` for trial-level data (one row per trial, as from
[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)),
where ids are then shown as `"id/trial"`. Values are compared as numbers
when the solution column is numeric (so `"4"` matches `4`), as dates
when it is a date, and otherwise as text ignoring case and surrounding
spaces. A value set to `NA` where the solution has one is counted
separately from a wrong value, because it may be a defensible choice.

## See also

[`truffle_grade_class()`](https://ianhussey.github.io/truffle/reference/truffle_grade_class.md)
to grade a whole class;
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md),
[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)

## Examples

``` r
ex <- truffle_exercise(n_per_condition = 40, difficulty = "easy", seed = 1)

# a perfect submission
truffle_grade(ex$solution, ex)
#> Rows: 80 rows submitted, 80 expected
#>   all correct
#> Columns:
#>   all correct
#> Values (in shared rows and columns):
#>   all correct
#> Results:
#>  scale statistic solution submission difference
#>     X1         n 5.50e+01   5.50e+01          0
#>     X1         d 1.16e+00   1.16e+00          0
#>     X1         t 4.29e+00   4.29e+00          0
#>     X1         p 7.74e-05   7.74e-05          0
#>     X1     alpha 8.83e-01   8.83e-01          0

# a careless one: the dirty data with only the column names fixed
attempt <- ex$dirty
map <- dirt_log(ex)$name_map
names(attempt) <- map$old[match(names(attempt), map$new)]
truffle_grade(attempt, ex)
#> Rows: 83 rows submitted, 80 expected
#>   duplicated ids (3): 7, 9, 15
#> Columns:
#>   all correct
#> Values (in shared rows and columns):
#>    column compared match set_na filled_na wrong
#>       age       80    72      4         0     4
#>    gender       80    70      0         0    10
#>  X1_item1       80    78      0         2     0
#>  X1_item2       80    78      0         2     0
#>  X1_item3       80    72      0         8     0
#>  X1_item4       80    79      0         1     0
#>  X1_item5       80    77      0         3     0
#>  X1_item6       80    79      0         1     0
#>  X1_item7       80    78      0         2     0
#> Results:
#>  scale statistic solution submission difference
#>     X1         n 5.50e+01     74.000     19.000
#>     X1         d 1.16e+00      0.371     -0.785
#>     X1         t 4.29e+00      1.590     -2.700
#>     X1         p 7.74e-05      0.116      0.116
#>     X1     alpha 8.83e-01     -0.020     -0.903
```
