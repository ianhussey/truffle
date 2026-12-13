# Add a messy date column (pipe-friendly)

Appends a column of mixed-format dates/times to a data frame, suitable
for teaching data cleaning. Designed to be used inside tidy pipelines.

## Usage

``` r
dirt_dates(
  .data,
  col = "date",
  start = "2022-01-01",
  end = "2025-12-31",
  p_na = 0.02,
  probs = NULL,
  p_outside = 0,
  p_ambiguous = 0,
  p_tz_shift = 0,
  n_formats = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- col:

  Name of the column to create (string or bare name). Default: "date".

- start, end:

  Character or Date; inclusive date range to sample from (defaults:
  "2022-01-01" .. "2025-12-31").

- p_na:

  Proportion of empty strings to inject (default 0.02).

- probs:

  Optional named probabilities for formats. Names must be from:
  `c("iso","ymd_slash","dmy_slash","mdy_slash","dmy_dot","mon_d_yyyy","d_mon_yyyy","iso_datetime")`.

- p_outside:

  Proportion of non-empty dates moved outside the data-collection window
  (up to a year before `start` or after `end`), so students must check
  dates against the study period. Default 0.

- p_ambiguous:

  Proportion of non-empty dates rewritten as day/month or month/day with
  a day of 12 or less (e.g., `"03/04/2024"`), whose order cannot be read
  from the value alone. Default 0.

- p_tz_shift:

  Proportion of non-empty dates rewritten as date-times shortly before
  or after midnight with a UTC offset, so that the date changes when
  converted to UTC (e.g., `"2024-03-04T23:30:00-05:00"`). Default 0.

- n_formats:

  Optional number of formats to draw at random for this dataset (from
  those with non-zero probability), so different datasets mix different
  formats. The formats used are recorded in the attribute
  `"date_formats"`. Default `NULL` (all formats).

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame equal to `.data` with the new messy date column appended.
The attribute `"true_dates"` holds the intended dates as a `Date` vector
(`NA` where the entry is empty), so cleaned dates can be checked.

## Examples

``` r
dat <- data.frame(id = 1:10)
dirt_dates(dat, col = "date", seed = 42)
#>    id         date
#> 1   1  15 Jul 2023
#> 2   2   2022-11-17
#> 3   3   03/22/2025
#> 4   4   02.01.2025
#> 5   5   2025-06-05
#> 6   6   2025-03-15
#> 7   7   2023/09/26
#> 8   8   18.02.2022
#> 9   9 Feb 25, 2025
#> 10 10   2025-08-19

# bare column names also work
dirt_dates(dat, date_of_testing, seed = 42)
#>    id date_of_testing
#> 1   1     15 Jul 2023
#> 2   2      2022-11-17
#> 3   3      03/22/2025
#> 4   4      02.01.2025
#> 5   5      2025-06-05
#> 6   6      2025-03-15
#> 7   7      2023/09/26
#> 8   8      18.02.2022
#> 9   9    Feb 25, 2025
#> 10 10      2025-08-19
# dates outside the study period, ambiguous day/month order, timezones
out <- dirt_dates(dat, p_outside = 0.2, p_ambiguous = 0.3, p_tz_shift = 0.2,
                  seed = 1)
out
#>    id                      date
#> 1   1 2021-02-09T09:37:46-05:00
#> 2   2 2023-11-10T23:57:38-08:00
#> 3   3                05/09/2022
#> 4   4                2024-07-18
#> 5   5                10/04/2023
#> 6   6 2022-10-26T23:23:31-05:00
#> 7   7                2022-09-27
#> 8   8                25/04/2025
#> 9   9               26 Jan 2021
#> 10 10                06/08/2023
attr(out, "true_dates")
#>  [1] "2021-02-09" "2023-11-10" "2022-05-09" "2024-07-18" "2023-04-10"
#>  [6] "2022-10-26" "2022-09-27" "2025-04-25" "2021-01-26" "2023-08-06"
```
