# Inject Missingness (Clean or Messy Encodings; MCAR, MAR or MNAR)

Introduce missingness into columns (default: those whose names begin
with `"X"`; see `cols` and `col_pattern`). Two modes are supported:

- **Clean** (`dirtier = FALSE`): replaces a proportion of cells with
  genuine `NA` values (no type changes).

- **Messy encodings** (`dirtier = TRUE`): replaces a proportion of cells
  with a mixture of encodings (e.g., `NA`, `"NA"`, `-99`, `-999`, empty
  strings, `"missing"`). Targeted columns are coerced to *character* to
  accommodate mixed types, which is useful for teaching data cleaning.

## Usage

``` r
dirt_missingness(
  .data,
  prop = 0.05,
  dirtier = TRUE,
  pool = c(NA, "NA", -99, -999, "", "missing"),
  probs = NULL,
  cols = NULL,
  col_pattern = "^X",
  mechanism = c("MCAR", "MAR", "MNAR"),
  mar_col = NULL,
  strength = 2,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- prop:

  Numeric in \[0,1\]. Proportion of cells to replace in each targeted
  column.

- dirtier:

  Logical. If `FALSE`, insert genuine `NA`s only. If `TRUE`, inject
  mixed encodings (columns become character). Default `TRUE`.

- pool:

  Replacement tokens used when `dirtier = TRUE`. Either a vector used
  for every column (default `c(NA, "NA", -99, -999, "", "missing")`), or
  a named list giving different tokens per column, e.g.
  `list(age = c("prefer not to say", ""), .default = c(-99, NA))`. List
  elements are matched by column name; `.default` is used for the
  remaining columns (if absent, the default vector is used). Or
  `"random"`: 2 to 4 codes are drawn per dataset from a larger pool
  (e.g., -9, 999, `"."`, `"n/a"`, `"refused"`), so the codes differ
  between datasets. The codes used are recorded in the attribute
  `"missing_codes"`.

- probs:

  Optional numeric vector of the same length as `pool` giving
  replacement probabilities (renormalized). Only used when `pool` is a
  vector. If `NULL`, uses equal probabilities.

- cols:

  Optional character vector of column names to modify. Overrides
  `col_pattern`.

- col_pattern:

  Regular expression for selecting columns to modify (default `"^X"` =
  columns whose names start with `"X"`). Ignored when `cols` is given.

- mechanism:

  One of `"MCAR"` (default), `"MAR"` or `"MNAR"`.

- mar_col:

  For `mechanism = "MAR"`: name of the column that missingness depends
  on.

- strength:

  For MAR and MNAR: how strongly missingness depends on the ranked
  values. The highest-ranked row is `exp(strength)` times as likely to
  be missing as the lowest. Default 2 (about 7 times).

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A modified data frame:

- If `dirtier = FALSE`: same column types as input; `NA`s inserted.

- If `dirtier = TRUE`: targeted columns are coerced to *character* and
  contain a mix of encodings (e.g., `NA`, `"NA"`, `-99`, etc.).

## Details

Three missingness mechanisms are available via `mechanism`:

- **MCAR** (default): every cell is equally likely to be missing.

- **MAR**: missingness depends on another observed column, `mar_col`
  (e.g., older participants or one condition skip more items). Rows with
  higher values of `mar_col` (or later factor levels) are more likely to
  be missing.

- **MNAR**: missingness depends on the missing value itself: higher
  values are more likely to be skipped, so ignoring it biases means
  downward.

`round(prop * n)` cells per targeted column are replaced (where `n` is
the number of rows), chosen independently across columns. For MNAR, only
non-missing cells can be chosen. With `dirtier = FALSE` and
`mechanism = "MCAR"`,
[`missMethods::delete_MCAR()`](https://rdrr.io/pkg/missMethods/man/delete_MCAR.html)
is used, as in earlier versions. Coercion to character preserves `NA` as
`NA_character_` while other tokens are inserted as strings.

## See also

[`delete_MCAR`](https://rdrr.io/pkg/missMethods/man/delete_MCAR.html)

## Examples

``` r
set.seed(1)
df <- data.frame(id = 1:6,
                 X1 = sample(1:5, 6, TRUE),
                 X2 = sample(1:5, 6, TRUE),
                 Y  = rnorm(6))

# Clean MCAR: only genuine NA, numeric types preserved
clean <- dirt_missingness(df, prop = 0.2, dirtier = FALSE)

# Messy encodings: columns X* become character with mixed "missing" tokens
messy <- dirt_missingness(df, prop = 0.2, dirtier = TRUE,
                          pool = c(NA, "NA", -99, ""),  # customize as needed
                          seed = 42)

# Different codes in items and demographics
df$age <- c(23, 31, 45, 19, 27, 38)
dirt_missingness(df, prop = 0.3, cols = c("X1", "X2", "age"),
                 pool = list(age = c("prefer not to say", ""),
                             .default = c(-99, NA)),
                 seed = 1)
#>   id  X1  X2            Y age
#> 1  1 -99   2 -0.005767173  23
#> 2  2   4 -99  2.404653389    
#> 3  3   1   3  0.763593461  45
#> 4  4 -99   1 -0.799009249  19
#> 5  5   5 -99 -1.147657009  27
#> 6  6   3   5 -0.289461574    

# Missing not at random: high scores are skipped more often
dat <- data.frame(X1 = rep(1:7, 30))
out <- dirt_missingness(dat, prop = 0.3, dirtier = FALSE,
                        mechanism = "MNAR", seed = 1)
c(true_mean = mean(dat$X1), observed_mean = mean(out$X1, na.rm = TRUE))
#>     true_mean observed_mean 
#>       4.00000       3.55102 
```
