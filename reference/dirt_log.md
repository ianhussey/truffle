# Collect the Records Left by Dirt Functions

Many `dirt_` functions record what they did in an attribute of their
output, e.g. the original column names
([`dirt_colnames()`](https://ianhussey.github.io/truffle/reference/dirt_colnames.md)),
which rows are duplicates
([`dirt_duplicates()`](https://ianhussey.github.io/truffle/reference/dirt_duplicates.md)),
the true dates
([`dirt_dates()`](https://ianhussey.github.io/truffle/reference/dirt_dates.md)),
or which participants were careless
([`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md)).
`dirt_log()` collects all of these into one list, as the instructor's
record of the dirt in a dataset.

## Usage

``` r
dirt_log(.data)
```

## Arguments

- .data:

  A data frame (or the character vector returned by
  [`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md))
  that has passed through `dirt_` functions, or an exercise from
  [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md),
  whose `dirty` data carry no attributes and whose record is kept in its
  `log`.

## Value

A named list with one element per record found, out of: `name_map`,
`duplicates`, `true_dates`, `date_formats`, `careless`, `checks`,
`test_rows`, `value_labels`, `survey_export`, `demographics`,
`missing_codes`, `untidy_pattern`, `impossible_kinds` and
`header_lines`. An empty list if there are none.

## Details

Row numbers in the records refer to the data as they were right after
that step; steps that add or remove rows later (e.g.,
[`dirt_duplicates()`](https://ianhussey.github.io/truffle/reference/dirt_duplicates.md)
or
[`dirt_test_rows()`](https://ianhussey.github.io/truffle/reference/dirt_test_rows.md))
shift them. Some operations, such as
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
or writing to a file, drop attributes, so call `dirt_log()` before
those.

## See also

[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)
for the answer key of the clean data.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 20, n_items = 4, seed = 1) |>
  truffle_demographics() |>
  dirt_demographics(gender_coding = "random", seed = 1) |>
  dirt_missingness(pool = "random", seed = 1) |>
  dirt_careless(prop = 0.1, seed = 1) |>
  dirt_colnames(seed = 1)
str(dirt_log(dat), max.level = 1)
#> List of 4
#>  $ name_map     :'data.frame':   8 obs. of  2 variables:
#>  $ careless     :'data.frame':   4 obs. of  2 variables:
#>  $ demographics :List of 2
#>  $ missing_codes: chr [1:2] "-9" ""
```
