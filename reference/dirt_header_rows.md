# Add Undesirable Header Rows

This function prepends arbitrary text rows above a data.frame's column
names. When written to disk, these rows will appear before the actual
header row, requiring the use of `readr::read_csv(skip = n)` to import
cleanly.

## Usage

``` r
dirt_header_rows(
  .data,
  headers = c("Study: depression RCT", "Data collected: 2025-08-17"),
  seed = NULL
)
```

## Arguments

- .data:

  A data.frame or tibble.

- headers:

  Character vector of header rows to prepend (e.g., dates, notes), or
  `"random"` to draw 1 to 4 lines (sometimes including a blank line) per
  dataset, so the number of lines to skip differs between datasets.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A character vector that can be written to disk with
[`readr::write_lines()`](https://readr.tidyverse.org/reference/read_lines.html)
or a similar function. Each header row is one line of text, followed by
the CSV data.

## See also

[`write_dirty()`](https://ianhussey.github.io/truffle/reference/write_dirty.md)
to write these lines, or a data frame, with footers, other delimiters,
encodings and line endings.

## Examples

``` r
dat <- data.frame(
  id = 1:3,
  score = c(10, 20, 15)
)
messy <- dirt_header_rows(dat)
messy
#> [1] "Study: depression RCT"      "Data collected: 2025-08-17"
#> [3] "id,score"                   "1,10"                      
#> [5] "2,20"                       "3,15"                      
#> attr(,"header_lines")
#> [1] 2

# Write to a temporary file, then re-import by skipping the header rows
path <- tempfile(fileext = ".csv")
writeLines(messy, path)
read.csv(path, skip = 2)
#>   id score
#> 1  1    10
#> 2  2    20
#> 3  3    15
unlink(path)
```
