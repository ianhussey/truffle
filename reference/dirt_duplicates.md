# Add Duplicate Rows

Adds duplicated rows to a data frame, for teaching deduplication. Three
kinds of duplicate are supported:

- **exact**: a copy of the row (`prop`);

- **near**: a resubmission by the same participant, with a few answers
  changed (`prop_near`). Exact-row deduplication will not catch these;
  the student has to deduplicate on the id and decide which version to
  keep;

- **partial**: an earlier, abandoned attempt, in which the later columns
  are missing (`prop_partial`). The complete version should usually be
  kept.

## Usage

``` r
dirt_duplicates(
  .data,
  prop = 0.05,
  replace = TRUE,
  prop_near = 0,
  prop_partial = 0,
  p_change = 0.2,
  keep_cols = c("id", "condition"),
  by_condition = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- prop:

  Numeric in \\\[0,1\]\\. Proportion of rows to duplicate exactly.
  Default 0.05.

- replace:

  Logical. If `TRUE`, a row can be duplicated more than once. Default
  `TRUE`.

- prop_near:

  Numeric in \\\[0,1\]\\. Proportion of rows that get a near duplicate.
  Default 0.

- prop_partial:

  Numeric in \\\[0,1\]\\. Proportion of rows that get a partial
  duplicate. Default 0.

- p_change:

  Numeric in \\(0,1\]\\. In a near duplicate, the proportion of
  changeable cells that change. Default 0.2.

- keep_cols:

  Character vector of columns never altered in near or partial
  duplicates. Default `c("id", "condition")`.

- by_condition:

  Optional named numeric vector of relative weights per condition, e.g.
  `c(control = 1, treatment = 3)`, so duplicates come mostly from some
  conditions and bias the group means if left in. Requires a `condition`
  column.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the duplicated rows added. If an `id` column is present,
rows are sorted by `id`. The attribute `"duplicates"` is a data frame
with one row per added row, giving its `row` in the output, the
`source_row` it copies in `.data`, and its `type` (`"exact"`, `"near"`
or `"partial"`).

## Details

Near and partial duplicates keep every column in `keep_cols` (by default
`id` and `condition`, where present) identical to the original row.
Numeric columns in a near duplicate change by plus or minus 1, kept
within the column's observed range.

## Examples

``` r
set.seed(123)
df <- data.frame(id = 1:10, X1_item1 = sample(1:7, 10, TRUE),
                 X1_item2 = sample(1:7, 10, TRUE))
dirt_duplicates(df, prop = 0.2)
#>    id X1_item1 X1_item2
#> 1   1        7        4
#> 2   2        7        6
#> 3   3        3        6
#> 4   4        6        1
#> 5   5        3        2
#> 6   6        2        3
#> 7   7        2        5
#> 8   8        6        3
#> 9   9        3        3
#> 10  9        3        3
#> 11  9        3        3
#> 12 10        5        1

# Resubmissions and abandoned attempts
out <- dirt_duplicates(df, prop = 0, prop_near = 0.2, prop_partial = 0.2,
                       seed = 1)
out
#>    id X1_item1 X1_item2
#> 1   1        7        4
#> 2   2        7        6
#> 3   2       NA       NA
#> 4   3        3        6
#> 5   3       NA       NA
#> 6   4        6        1
#> 7   4        7        1
#> 8   5        3        2
#> 9   6        2        3
#> 10  7        2        5
#> 11  8        6        3
#> 12  9        3        3
#> 13  9        3        4
#> 14 10        5        1
attr(out, "duplicates")
#>   row source_row    type
#> 1   3          2 partial
#> 2   5          3 partial
#> 3   7          4    near
#> 4  13          9    near
```
