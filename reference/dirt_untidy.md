# Make Data Untidy by Merging Variables into One Column

Breaks Tidy Data principles by storing more than one variable in a
single column, so students have to separate them (e.g., with
[`tidyr::separate_wider_delim()`](https://tidyr.tidyverse.org/reference/separate_wider_delim.html)).

## Usage

``` r
dirt_untidy(
  .data,
  col = NULL,
  cols = NULL,
  sep = "/",
  remove = TRUE,
  pattern = "block%d_trial%03d",
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- col:

  Name of the new column. When merging, defaults to the merged column
  names joined by `"_"` (e.g., `"age_gender"`); otherwise
  `"block_trial"`.

- cols:

  Optional character vector of two or more existing columns to merge.

- sep:

  Separator placed between the merged values. Default `"/"`.

- remove:

  Logical. Remove the merged columns? Default `TRUE`.

- pattern:

  For the block/trial column: a
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html) format with the
  block number first and the trial number second (default
  `"block%d_trial%03d"`), or `"random"` to draw a format per dataset
  (e.g., `"B3_T012"`, `"t12-b3"`), so parsing code written for one
  dataset does not fit the next. The format used is recorded in the
  attribute `"untidy_pattern"`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame. When merging, the new character column takes the place of
the first merged column; missing values are written as `"NA"`. Otherwise
the block/trial column is added at the end.

## Details

There are two modes:

- **Merge existing columns** (`cols` given): two or more existing
  columns, such as `age` and `gender`, are combined into one column
  (e.g., `"24/female"`) and the originals are removed. Because these are
  variables the analysis needs, the column has to be separated again.

- **Add a block/trial column** (`cols = NULL`, the default): a new
  column `col` is added that combines a block number and a zero-padded
  trial number, e.g. `"block3_trial005"`.

## Examples

``` r
dat <- data.frame(id = 1:5)
dirt_untidy(dat)
#>   id     block_trial
#> 1  1 block3_trial001
#> 2  2 block6_trial002
#> 3  3 block2_trial003
#> 4  4 block3_trial004
#> 5  5 block3_trial005

# Merge variables the analysis needs
dat <- truffle_demographics(data.frame(id = 1:5, condition = "control"))
dirt_untidy(dat, cols = c("age", "gender"))
#>   id   age_gender condition
#> 1  1 18/nonbinary   control
#> 2  2    38/female   control
#> 3  3      38/male   control
#> 4  4      27/male   control
#> 5  5    39/female   control
dirt_untidy(dat, cols = c("condition", "gender"), sep = "-", col = "group")
#>   id age             group
#> 1  1  18 control-nonbinary
#> 2  2  38    control-female
#> 3  3  38      control-male
#> 4  4  27      control-male
#> 5  5  39    control-female
```
