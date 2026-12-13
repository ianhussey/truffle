# Split Data into Two Files with Mismatched IDs

Splits a dataset into two tables that must be joined, as when
demographics and responses are collected or stored separately. The ids
in the second table are written differently (e.g., `"P007"` for 7,
sometimes with stray spaces or lower case), and a few participants
appear in only one table. Students must clean the keys, join the tables,
and check what was lost.

## Usage

``` r
dirt_split(
  .data,
  cols = intersect(c("age", "gender"), names(.data)),
  id_col = "id",
  id_prefix = "P",
  id_width = 3,
  p_messy_id = 0.05,
  p_only_first = 0.03,
  p_only_second = 0.03,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame with an id column.

- cols:

  Columns that go into the second table. Default `c("age", "gender")`
  where present.

- id_col:

  Name of the id column. Default `"id"`.

- id_prefix:

  Prefix for ids in the second table. Default `"P"`.

- id_width:

  Zero-padded width of the number after the prefix. Default 3.

- p_messy_id:

  Proportion of second-table ids with stray spaces or a lower-case
  prefix. Default 0.05.

- p_only_first, p_only_second:

  Proportion of participants who appear only in the first or only in the
  second table. Defaults 0.03.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A list of two data frames, `first` (the id and all other columns) and
`second` (the reformatted id and `cols`), in random row order for
`second`. The attribute `"unmatched"` lists the ids found in only one
table.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 10, n_items = 3, seed = 1) |>
  truffle_demographics()
parts <- dirt_split(dat, seed = 1)
head(parts$first)
#>   id condition X1_item1 X1_item2 X1_item3
#> 1  1   control        4        6        6
#> 2  3   control        2        3        4
#> 3  4   control        5        1        1
#> 4  5   control        5        6        6
#> 5  6   control        3        4        4
#> 6  7   control        5        4        4
head(parts$second)
#>     id age gender
#> 1 P012  43 female
#> 2 P015  33 female
#> 3 P002  24 female
#> 4 P006  27 female
#> 5 P017  29   male
#> 6 P011  32 female
attr(parts, "unmatched")
#> $only_first
#> [1] 1
#> 
#> $only_second
#> [1] 2
#> 
```
