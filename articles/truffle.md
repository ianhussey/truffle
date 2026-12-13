# Introduction to truffle

{truffle} is an R package for teaching data processing. It lets you
create datasets with known effects to be rediscovered (*truffles*, via
`truffle_` functions), and then create data-processing headaches that
have to be solved (*dirt*, via `dirt_` functions). Students then search
for truffles among the dirt.

Generated datasets can include demographics and item-level Likert
responses. Known effects (truffles) can be buried in the data, including
differences in sum-score means between conditions, known correlations
between outcomes’ sum scores, and known Cronbach’s alpha values for each
scale. Data can also be made messy, given impossible values, or given
missingness, to create data-processing challenges.

The package is intentionally narrow: it is designed for a specific
teaching use case. The `truffle_` functions generate between-groups
experiments (two or more conditions, equal or unequal group sizes) and
single-group cross-sectional data.

``` r

library(truffle)
library(dplyr)
library(tidyr)
library(ggplot2)
library(knitr)

set.seed(42)
```

## Create a truffle

### Generate clean data

The
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
function generates item-level Likert data for a between-groups
experiment with:

- Two conditions (control vs. treatment, renameable)
- An arbitrary number of outcome scales
- A known Cronbach’s alpha for each scale
- A known number of items per scale
- A known number of Likert response options (`1:k`)
- Known correlations between the latent scale scores
- A known *approximate* Cohen’s *d* between the two conditions (the
  recovered value differs from the requested one because of reliability,
  and distortion when converting continuous data to Likert)

``` r

dat_truffle <-
  truffle_likert(study_design = "factorial_between2",
                 n_per_condition = 30,
                 factors  = "X1_latent",
                 prefixes = "X1_item",
                 alpha = .70,
                 n_items = 5,
                 n_levels = 7,
                 approx_d_between_groups = 0.50,
                 seed = 42)

dat_truffle |>
  head() |>
  kable()
```

|  id | condition | X1_item1 | X1_item2 | X1_item3 | X1_item4 | X1_item5 |
|----:|:----------|---------:|---------:|---------:|---------:|---------:|
|   1 | control   |        6 |        5 |        4 |        6 |        2 |
|   2 | control   |        3 |        5 |        4 |        3 |        2 |
|   3 | control   |        5 |        6 |        5 |        6 |        5 |
|   4 | control   |        5 |        4 |        6 |        6 |        3 |
|   5 | control   |        4 |        5 |        3 |        2 |        4 |
|   6 | control   |        3 |        1 |        5 |        2 |        3 |

### Add demographics

``` r

dat_truffle <- dat_truffle |>
  truffle_demographics()

dat_truffle |>
  head() |>
  kable()
```

|  id | age | gender | condition | X1_item1 | X1_item2 | X1_item3 | X1_item4 | X1_item5 |
|----:|----:|:-------|:----------|---------:|---------:|---------:|---------:|---------:|
|   1 |  25 | female | control   |        6 |        5 |        4 |        6 |        2 |
|   2 |  21 | male   | control   |        3 |        5 |        4 |        3 |        2 |
|   3 |  23 | female | control   |        5 |        6 |        5 |        6 |        5 |
|   4 |  27 | female | control   |        5 |        4 |        6 |        6 |        3 |
|   5 |  45 | male   | control   |        4 |        5 |        3 |        2 |        4 |
|   6 |  44 | female | control   |        3 |        1 |        5 |        2 |        3 |

### Calculate sum scores by scale

``` r

dat_truffle_sumscores <- dat_truffle |>
  truffle_sum_scores_by_scale() |>
  select(condition, X1_sum)

# N, M, SD per condition
dat_truffle_sumscores |>
  pivot_longer(cols = starts_with("X"),
               names_to = "scale",
               values_to = "sum_score") |>
  group_by(scale, condition) |>
  summarize(n = n(),
            mean = round(mean(sum_score, na.rm = TRUE), 2),
            sd = round(sd(sum_score, na.rm = TRUE), 2),
            .groups = "drop") |>
  kable()
```

| scale  | condition |   n |  mean |   sd |
|:-------|:----------|----:|------:|-----:|
| X1_sum | control   |  30 | 19.53 | 4.24 |
| X1_sum | treatment |  30 | 21.80 | 4.48 |

### Check the generated data

[`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md)
recovers Cohen’s *d* per scale, the correlation matrix among sum scores,
Cronbach’s alpha, and item-level histograms by condition. It also works
for cross-sectional data, where it skips Cohen’s *d*.

``` r

check <- truffle_check(dat_truffle)

check$cohens_d
#>   X1 
#> 0.52
check$r
#>    X1
#> X1  1
check$alpha
#>   X1 
#> 0.55
check$item_histograms
```

![](truffle_files/figure-html/unnamed-chunk-5-1.png)

### The answer key

Every dataset from
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
carries an answer key.
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)
returns the values the data were generated from (`targets`, `target_r`),
which items belong to which scale (`items`), and the results a correct
analysis of this exact clean dataset gives (`results`, `r`): N, M and SD
per condition, Cohen’s *d* with a 95% confidence interval, Student’s
*t*-test, and Cronbach’s alpha. Students should match the sample
results, not the population targets.

``` r

key <- truffle_key(dat_truffle)

key$targets |>
  kable()
```

| scale | prefix  | n_items | n_levels | alpha | approx_d |
|:------|:--------|--------:|---------:|------:|---------:|
| X1    | X1_item |       5 |        7 |   0.7 |      0.5 |

``` r


key$results |>
  kable(digits = 2)
```

| scale | n | n_control | mean_control | sd_control | n_treatment | mean_treatment | sd_treatment | d | d_ci_lower | d_ci_upper | t | df | p | alpha |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| X1 | 60 | 30 | 19.53 | 4.24 | 30 | 21.8 | 4.48 | 0.52 | 0.01 | 1.03 | 2.01 | 58 | 0.05 | 0.55 |

Extract the key right after generating the data: some operations, such
as [`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
or writing to a file, drop it.

### Reverse-keyed items

Most real questionnaires include negatively worded items that must be
reversed before scoring. `reverse_items` reverse-keys either a number of
randomly chosen items per scale or the named items. The key records
which ones, and its results are computed on correctly keyed scores.

``` r

dat_rev <- truffle_likert(n_per_condition = 100,
                          n_items = 6,
                          n_levels = 7,
                          approx_d_between_groups = 0.5,
                          reverse_items = 2,
                          seed = 42)

truffle_key(dat_rev)$items |>
  kable()
```

| item     | scale | reversed |
|:---------|:------|:---------|
| X1_item1 | X1    | FALSE    |
| X1_item2 | X1    | TRUE     |
| X1_item3 | X1    | TRUE     |
| X1_item4 | X1    | FALSE    |
| X1_item5 | X1    | FALSE    |
| X1_item6 | X1    | FALSE    |

``` r


# forgetting to reverse them lowers alpha and attenuates d
dat_rev |>
  snuffle_sum_scores("X1_", min = 1, max = 7) |>
  group_by(condition) |>
  summarize(mean_naive = mean(X1_sumscore))
#> # A tibble: 2 × 2
#>   condition mean_naive
#>   <chr>          <dbl>
#> 1 control         23.9
#> 2 treatment       24.8

reversed <- truffle_key(dat_rev)$items$item[truffle_key(dat_rev)$items$reversed]

dat_rev |>
  snuffle_sum_scores("X1_", min = 1, max = 7, reverse = reversed) |>
  group_by(condition) |>
  summarize(mean_correct = mean(X1_sumscore))
#> # A tibble: 2 × 2
#>   condition mean_correct
#>   <chr>            <dbl>
#> 1 control           23.5
#> 2 treatment         26.0
```

[`truffle_sum_scores_by_scale()`](https://ianhussey.github.io/truffle/reference/truffle_sum_scores_by_scale.md)
reads the key too, so for the instructor it reverses these items
automatically (and gives the same means as `mean_correct`). Once the
data have lost their key, for example after being written to a file,
nothing tells it which items to reverse.

## Add dirt

Now generate data for the same study, but add dirt step by step.

``` r

dat <-
  truffle_likert(n_per_condition = 30,
                 factors  = "X1_latent",
                 prefixes = "X1_item",
                 alpha = .70,
                 n_items = 5,
                 n_levels = 7,
                 approx_d_between_groups = 0.50,
                 seed = 42) |>
  # messy demographics with misspellings and erroneous entries
  dirt_demographics() |>
  # impossible values beyond the scale range
  dirt_impossible_values(prop = .04, replacement_value = 8) |>
  # reaction times, then format them with thousands separators and units
  mutate(completion_time = truffle_reaction_times(n = n())) |>
  dirt_numbers(cols = "completion_time") |>
  # mixed date formats
  dirt_dates(col = "date") |>
  # missingness with irregular codings
  dirt_missingness(prop = .05) |>
  # a column holding more than one variable (block and trial)
  dirt_untidy(col = "block_trial") |>
  # duplicate rows
  dirt_duplicates(prop = 0.05) |>
  # move some columns before mangling the names makes it hard
  relocate(date, .after = "id") |>
  relocate(completion_time, .after = "id") |>
  relocate(block_trial, .after = "id") |>
  # poorly named columns that disagree with R
  dirt_colnames()

dat |>
  head() |>
  kable()
```

| id | blocktrial | completionTime_old | date | age | gender | Condit ion | X1_item1 | X1_item2 | X1_item3 | X1_item4 | X1_item5 |
|---:|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| 1 | block3_trial001 | 1,464 ms | 25 Sep 2023 | 25 | female | control | 6 | 5 | 4 | 8 | 2 |
| 2 | block2_trial002 | 1,128 ms | 28.02.2023 | 21 | male | control | 3 | 5 | 4 | 3 | 8 |
| 3 | block3_trial003 | 860 ms | 2025-11-27 | 23 | femle | control | 5 | 6 | 5 | 6 | 5 |
| 4 | block2_trial004 | 1,230 ms | Mar 10, 2025 | 27 | female | control | 5 | 4 | 6 | 6 | 3 |
| 5 | block3_trial005 | 1,049 ms | 19.12.2022 | 45 | male | control | 4 | 5 | 8 | 2 | 4 |
| 6 | block5_trial006 | 1,651 ms | 20 Nov 2025 | 44 | female | control | 3 | 1 | 5 | 2 | 3 |

Header rows can also be prepended, so that reading the file into R
requires skipping them. Here we write to a temporary file and read it
back both naively and correctly.

``` r

dat_with_header <- dat |>
  dirt_header_rows()

path <- file.path(tempdir(), "dat_truffle_and_dirt.csv")
readr::write_lines(dat_with_header, path)

# naive import: the header rows corrupt the parse
readr::read_csv(path, show_col_types = FALSE) |>
  head(3) |>
  kable()
```

| Study: depression RCT |
|:---|
| Data collected: 2025-08-17 |
| id,blocktrial,completionTime_old,date,age,gender,Condit ion,X1_item1,X1_item2,X1_item3,X1_item4,X1_item5 |
| 1,block3_trial001,“1,464 ms”,25 Sep 2023,25,female,control,6,5,4,8,2 |

``` r


# correct import: skip the two header rows
readr::read_csv(path, skip = 2, show_col_types = FALSE) |>
  head(3) |>
  kable()
```

| id | blocktrial | completionTime_old | date | age | gender | Condit ion | X1_item1 | X1_item2 | X1_item3 | X1_item4 | X1_item5 |
|---:|:---|:---|:---|:---|:---|:---|:---|---:|:---|---:|:---|
| 1 | block3_trial001 | 1,464 ms | 25 Sep 2023 | 25 | female | control | 6 | 5 | 4 | 8 | 2 |
| 2 | block2_trial002 | 1,128 ms | 28.02.2023 | 21 | male | control | 3 | 5 | 4 | 3 | 8 |
| 3 | block3_trial003 | 860 ms | 2025-11-27 | 23 | femle | control | 5 | 6 | 5 | 6 | 5 |

``` r


unlink(path)
```

### More realistic dirt

Most `dirt_` functions have options that make the mess closer to what
real studies produce, and that change the answer if the data are not
cleaned. All of them are off by default, so existing code gives the same
data as before.

``` r

dat_real <-
  truffle_likert(n_per_condition = 30,
                 factors  = "X1_latent",
                 prefixes = "X1_item",
                 alpha = .70,
                 n_items = 5,
                 n_levels = 7,
                 approx_d_between_groups = 0.50,
                 seed = 42) |>
  # known demographics, then dirtied in place: typos and birth years in age
  truffle_demographics() |>
  dirt_demographics(p_age_typo = .05, p_birth_year = .05, seed = 1) |>
  # out-of-range values that look plausible: 0, 8 and 77 on a 7-point scale
  dirt_impossible_values(prop = .03, n_levels = 7, seed = 1) |>
  # high scorers skip items more often (missing not at random), and
  # different missing codes in items and demographics
  dirt_missingness(prop = .05, mechanism = "MNAR",
                   cols = c(paste0("X1_item", 1:5), "age"),
                   pool = list(age = c("prefer not to say", ""),
                               .default = c(-99, NA)),
                   seed = 1) |>
  # hand-typed completion times in mixed formats
  mutate(completion_time = truffle_reaction_times(n = n(), seed = 1)) |>
  dirt_numbers(cols = "completion_time", p_mixed = .2, p_approx = .05,
               p_range = .05, seed = 1) |>
  # dates outside the study period, ambiguous day/month order, timezones
  dirt_dates(col = "date", start = "2025-03-01", end = "2025-06-30",
             p_outside = .05, p_ambiguous = .1, p_tz_shift = .05, seed = 1) |>
  # condition and gender stored in one column
  dirt_untidy(cols = c("condition", "gender")) |>
  # resubmissions with changed answers, and abandoned first attempts
  dirt_duplicates(prop = 0, prop_near = .05, prop_partial = .05, seed = 1) |>
  # column names as in a survey-platform export
  dirt_colnames(style = "platform")

dat_real |>
  head() |>
  kable()
```

| id | Q1 | Q2 | Q3_1 | Q3_2 | Q3_3 | Q3_4 | Q3_5 | Q4 | Q5 |
|---:|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| 1 | 25 | control/female | 6 | 5 | 4 | NA | 2 | 1.11 s | 2025-06-29T01:57:12+05:30 |
| 2 | 21 | control/male | 3 | 5 | 4 | NA | 2 | 1,359 ms | 05/07/2025 |
| 3 | 23 | control/female | 5 | 6 | 5 | 6 | 5 | 1,053 ms | 08 Apr 2025 |
| 4 | 27 | control/female | 5 | 4 | 6 | 6 | 3 | 1970 ms | 03/01/2025 |
| 4 | 27 | control/female | 5 | 4 | 6 | 6 | 3 | 1970 ms | 03/01/2025 |
| 5 | 45 | control/male | 4 | 5 | 3 | 2 | 4 | 1,411 ms | 03.04.2025 |

``` r


# what each platform-style column holds
attr(dat_real, "name_map") |>
  kable()
```

| old              | new  |
|:-----------------|:-----|
| id               | id   |
| age              | Q1   |
| condition_gender | Q2   |
| X1_item1         | Q3_1 |
| X1_item2         | Q3_2 |
| X1_item3         | Q3_3 |
| X1_item4         | Q3_4 |
| X1_item5         | Q3_5 |
| completion_time  | Q4   |
| date             | Q5   |

[`write_dirty()`](https://ianhussey.github.io/truffle/reference/write_dirty.md)
adds problems that only exist in files, such as notes above and below
the data, semicolon delimiters with decimal commas, Latin-1 encoding and
Windows line endings.

``` r

path <- file.path(tempdir(), "dat_european_export.csv")
write_dirty(dat_real, path,
            headers = "Exported from the lab PC, 2025-07-01",
            footers = "End of export",
            delim = ";", decimal_mark = ",", encoding = "latin1",
            eol = "\r\n")

# correct import: skip the note, use ';' and ',' and drop the footer line
readr::read_delim(path, delim = ";", skip = 1,
                  locale = readr::locale(decimal_mark = ",", encoding = "latin1"),
                  n_max = nrow(dat_real), show_col_types = FALSE) |>
  head(3) |>
  kable()
```

| id | Q1 | Q2 | Q3_1 | Q3_2 | Q3_3 | Q3_4 | Q3_5 | Q4 | Q5 |
|---:|:---|:---|---:|---:|---:|---:|---:|:---|:---|
| 1 | 25 | control/female | 6 | 5 | 4 | NA | 2 | 1.11 s | 2025-06-29T01:57:12+05:30 |
| 2 | 21 | control/male | 3 | 5 | 4 | NA | 2 | 1,359 ms | 05/07/2025 |
| 3 | 23 | control/female | 5 | 6 | 5 | 6 | 5 | 1,053 ms | 08 Apr 2025 |

``` r


unlink(path)
```

### Dirt that changes the answer

Some dirt does more than break the code: left in, it gives a wrong but
plausible answer.
[`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md)
replaces some participants’ responses with straight-lining, midpoint,
alternating or random patterns.
[`dirt_checks()`](https://ianhussey.github.io/truffle/reference/dirt_checks.md)
adds attention checks and a manipulation check, which careless
participants mostly fail.
[`dirt_test_rows()`](https://ianhussey.github.io/truffle/reference/dirt_test_rows.md)
adds the rows researchers leave behind when testing their survey.
`by_condition` concentrates careless responders, impossible values or
duplicates in one condition, where they bias the group difference.

``` r

dat_bias <-
  truffle_likert(n_per_condition = 150,
                 n_items = 6,
                 alpha = .85,
                 approx_d_between_groups = 0.6,
                 seed = 42) |>
  dirt_careless(prop = .2, types = c("midpoint", "random"),
                by_condition = c(control = 1, treatment = 3), seed = 1) |>
  dirt_checks(seed = 1) |>
  dirt_test_rows(seed = 1)

checks <- attr(dat_bias, "checks")$attention
checks
#>              column instructed
#> 1 attention_check_1          1
#> 2 attention_check_2          5

passed <- dat_bias |>
  filter(!id %in% c(0, 999, 9999),
         attention_check_1 == checks$instructed[1],
         attention_check_2 == checks$instructed[2],
         manipulation_check == condition)

c(clean = truffle_key(dat_bias)$results$d,
  all_rows = unname(truffle_check(dat_bias)$cohens_d),
  after_exclusions = unname(truffle_check(passed)$cohens_d)) |>
  round(2)
#>            clean         all_rows after_exclusions 
#>             0.66             0.43             0.58
```

### More types of dirt

Further `dirt_` functions reproduce problems from real data collection:

- [`dirt_categories()`](https://ianhussey.github.io/truffle/reference/dirt_categories.md):
  inconsistent labels in a categorical column (`"control "`,
  `"CONTROL"`, `"cont"`, typos, synonyms).
- [`dirt_value_labels()`](https://ianhussey.github.io/truffle/reference/dirt_value_labels.md):
  responses as text labels (`"Somewhat agree"`) that must be recoded in
  the right order.
- [`dirt_long()`](https://ianhussey.github.io/truffle/reference/dirt_long.md):
  items in long format, one row per participant and item.
- [`dirt_split()`](https://ianhussey.github.io/truffle/reference/dirt_split.md):
  demographics in a separate table, with ids written differently
  (`"P007"`, `" p012"`) and a few participants in only one table.
- [`dirt_free_text()`](https://ianhussey.github.io/truffle/reference/dirt_free_text.md):
  a comments column with commas, quotes, line breaks and accented
  characters.
- [`dirt_pii()`](https://ianhussey.github.io/truffle/reference/dirt_pii.md):
  names, email and IP addresses (all fictional) that must be removed
  before sharing.
- [`dirt_survey_export()`](https://ianhussey.github.io/truffle/reference/dirt_survey_export.md):
  metadata columns, preview rows, unfinished responses and two extra
  header rows, as in survey-platform exports.

``` r

dat_types <-
  truffle_likert(n_per_condition = 20, n_items = 4, n_levels = 5, seed = 42) |>
  truffle_demographics() |>
  dirt_categories(prop = .2, seed = 1) |>
  dirt_value_labels(p_inconsistent = .05, seed = 1)

table(dat_types$condition)
#> 
#>     control     CONTROL    control    treatment   Treatment   TREATMENT 
#>          16           3           1          16           2           1 
#> treatment   
#>           1

dat_types |>
  select(id, condition, X1_item1, X1_item2) |>
  head() |>
  kable()
```

|  id | condition | X1_item1                   | X1_item2                   |
|----:|:----------|:---------------------------|:---------------------------|
|   1 | CONTROL   | Agree                      | Neither agree nor disagree |
|   2 | control   | Disagree                   | Strongly disagree          |
|   3 | control   | Agree                      | Neither agree nor disagree |
|   4 | CONTROL   | Agree                      | Strongly agree             |
|   5 | control   | Neither agree nor disagree | Strongly agree             |
|   6 | control   | Neither agree nor disagree | Neither agree nor disagree |

``` r


parts <- dirt_split(dat_types, seed = 1)
head(parts$second) |>
  kable()
```

| id   | age | gender |
|:-----|----:|:-------|
| P018 |  21 | female |
| P034 |  26 | male   |
| P021 |  24 | female |
| P038 |  26 | female |
| P010 |  34 | male   |
| P007 |  18 | female |

``` r


dirt_survey_export(dat_types, seed = 1)[1:5, c(1, 3, 4, 6, 9:12)] |>
  kable()
```

| StartDate | Status | Progress | Finished | id | age | gender | condition |
|:---|:---|:---|:---|:---|:---|:---|:---|
| Start Date | Response Type | Progress | Finished | Participant ID | What is your age? | What is your gender? | Condition (assigned by the survey) |
| {“ImportId”:“startDate”} | {“ImportId”:“status”} | {“ImportId”:“progress”} | {“ImportId”:“finished”} | {“ImportId”:“QID1”} | {“ImportId”:“QID2”} | {“ImportId”:“QID3”} | {“ImportId”:“QID4”} |
| 2025-02-24 13:43:33 | Survey Preview | 100 | TRUE | 4 | 19 | female | CONTROL |
| 2025-02-27 04:50:27 | Survey Preview | 100 | TRUE | 39 | 28 | female | Treatment |
| 2025-03-03 12:09:11 | IP Address | 83 | FALSE | 1 | 28 | nonbinary | CONTROL |

### Different dirt in every dataset

If every dataset contains the same misspellings and the same missing
codes, a cleaning script written once solves every later exercise.
Several options draw the kind of dirt at random for each dataset
instead, so students have to look at the data each time:

- `dirt_demographics(gender_coding = "random", typos = "generated")`:
  genders written as words, letters, numbers or in German, with newly
  generated typos.
- `dirt_missingness(pool = "random")`: 2 to 4 missing codes drawn from a
  larger pool.
- `dirt_dates(n_formats = 3)`: a different subset of date formats.
- `dirt_untidy(pattern = "random")`: a different block/trial format.
- `dirt_header_rows(headers = "random")`: a different number of lines to
  skip.
- `dirt_impossible_values(replacement_value = "random")`: different
  kinds of impossible value.

[`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)
collects what each step did into one list for the instructor.

``` r

make_dataset <- function(seed) {
  truffle_likert(n_per_condition = 30, n_items = 4, seed = seed) |>
    truffle_demographics() |>
    dirt_demographics(gender_coding = "random", typos = "generated",
                      p_fmt_misspell = .15, seed = seed) |>
    dirt_missingness(prop = .05, pool = "random", seed = seed) |>
    dirt_dates(n_formats = 3, seed = seed)
}

for (s in 1:2) {
  log <- dirt_log(make_dataset(s))
  cat("Dataset", s, "\n",
      " gender coding:", log$demographics$gender_coding, "\n",
      " missing codes:", paste0("'", log$missing_codes, "'", collapse = ", "), "\n",
      " date formats: ", paste(log$date_formats, collapse = ", "), "\n")
}
#> Dataset 1 
#>   gender coding: numbers 
#>   missing codes: '-9', '' 
#>   date formats:  iso, dmy_dot, d_mon_yyyy 
#> Dataset 2 
#>   gender coding: german 
#>   missing codes: ' ', '99' 
#>   date formats:  dmy_slash, dmy_dot, d_mon_yyyy
```

### Ready-made exercises

[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
applies a sensible chain of dirt at one of three difficulties, and
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
makes a complete exercise (dirty data, brief, codebook, solution and
answer key) in one call.
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
compares a student’s cleaned data with the solution. See
[`vignette("exercises", package = "truffle")`](https://ianhussey.github.io/truffle/articles/exercises.md).

## Snuffle functions to help find truffles

`snuffle_` functions help the user find truffles (underlying effects)
among the dirt (data-processing issues).

### Sum scores

Calculating sum scores is a very common task, and yet there are a
surprising number of ways to get it wrong given impossible scores,
missingness, and reversed items.
[`snuffle_sum_scores()`](https://ianhussey.github.io/truffle/reference/snuffle_sum_scores.md)
computes sum scores (optionally imputing missing values from each
participant’s mean), excludes out-of-range values, and returns
diagnostics on missing and impossible items. It can also reverse-score
specified items.

``` r

dat_snuffle <-
  truffle_likert(n_per_condition = 20,
                 factors  = "X1_latent",
                 prefixes = "X1_item",
                 alpha = .70,
                 n_items = 5,
                 n_levels = 7,
                 approx_d_between_groups = 0.50,
                 seed = 42) |>
  truffle_demographics() |>
  dirt_missingness(prop = .10, dirtier = FALSE) |>
  dirt_impossible_values(prop = .04, replacement_value = 8)

dat_snuffle |>
  snuffle_sum_scores("X1_", min = 1, max = 7, id_col = "id") |>
  select(id, condition, X1_sumscore, X1_nonmissing_n, X1_impossible_n) |>
  head(10) |>
  kable()
```

|  id | condition | X1_sumscore | X1_nonmissing_n | X1_impossible_n |
|----:|:----------|------------:|----------------:|----------------:|
|   1 | control   |          NA |               3 |               0 |
|   2 | control   |          NA |               4 |               0 |
|   3 | control   |          NA |               4 |               1 |
|   4 | control   |          25 |               5 |               0 |
|   5 | control   |          NA |               4 |               0 |
|   6 | control   |          NA |               3 |               1 |
|   7 | control   |          22 |               5 |               0 |
|   8 | control   |          22 |               5 |               0 |
|   9 | control   |          NA |               4 |               0 |
|  10 | control   |          NA |               4 |               0 |

## More complicated truffles

### Multiple correlated outcomes

``` r

dat_complex <-
  truffle_likert(n_per_condition = 100,
                 factors  = c("X1_latent", "X2_latent", "X3_latent"),
                 prefixes = c("X1_item", "X2_item", "X3_item"),
                 alpha = c(.70, .75, .80),
                 n_items = c(6, 5, 7),
                 n_levels = 7,
                 r_among_outcomes = 0.50,
                 approx_d_between_groups = c(0.50, 0.20, 1.00),
                 seed = 42)

complex_check <- truffle_check(dat_complex)
complex_check$cohens_d
#>   X1   X2   X3 
#> 0.49 0.30 0.70
complex_check$r
#>      X1   X2   X3
#> X1 1.00 0.31 0.34
#> X2 0.31 1.00 0.35
#> X3 0.34 0.35 1.00
```

### Cross-sectional data

The cross-sectional design lets you specify a full latent correlation
matrix among outcomes and recover it from the sum scores.

``` r

R <- matrix(c( 1, .1, .3,
              .1,  1, .5,
              .3, .5,  1),
            3, 3, byrow = TRUE)

dat_cs <-
  truffle_likert(study_design = "crosssectional",
                 n_per_condition = 500,
                 factors  = c("X1_latent", "X2_latent", "X3_latent"),
                 prefixes = c("X1_item", "X2_item", "X3_item"),
                 alpha = c(.90, .90, .70),
                 n_items = c(10, 7, 15),
                 r_among_outcomes = R,
                 n_levels = c(10, 7, 7),
                 seed = 42) |>
  snuffle_sum_scores("X1_", min = 1, max = 10, id_col = "id") |>
  snuffle_sum_scores("X2_", min = 1, max = 7,  id_col = "id") |>
  snuffle_sum_scores("X3_", min = 1, max = 7,  id_col = "id")

dat_cs |>
  select(X1_sumscore, X2_sumscore, X3_sumscore) |>
  cor() |>
  round(2) |>
  kable()
```

|             | X1_sumscore | X2_sumscore | X3_sumscore |
|:------------|------------:|------------:|------------:|
| X1_sumscore |        1.00 |        0.13 |        0.24 |
| X2_sumscore |        0.13 |        1.00 |        0.33 |
| X3_sumscore |        0.24 |        0.33 |        1.00 |

### More than two conditions and unequal group sizes

`condition_names` can name any number of conditions, and
`n_per_condition` can give a different size for each. By default every
condition after the first differs from it by `approx_d_between_groups`;
`latent_means` sets each condition’s latent mean directly. With more
than two conditions, the answer key reports a one-way ANOVA instead of a
*t*-test.

``` r

dat_k <- truffle_likert(n_items = 6,
                        n_per_condition = c(60, 45, 45),
                        condition_names = c("waitlist", "CBT", "ACT"),
                        latent_means = c(0, 0.6, 0.3),
                        seed = 42)

truffle_key(dat_k)$results |>
  kable(digits = 2)
```

| scale | n | n_waitlist | mean_waitlist | sd_waitlist | n_CBT | mean_CBT | sd_CBT | n_ACT | mean_ACT | sd_ACT | F | df1 | df2 | p | eta_sq | alpha |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| X1 | 150 | 60 | 23.52 | 5.05 | 45 | 26.76 | 6.84 | 45 | 24.18 | 5.24 | 4.41 | 2 | 147 | 0.01 | 0.06 | 0.69 |

### Questionnaire-like scales

`scales` takes presets modeled on common questionnaires: the same number
of items and response options, a typical alpha, and the same
reverse-keyed item positions. Item columns are named after the scale
(e.g., `RSES_item2`). No item wording is included.

``` r

truffle_scale_presets()[, 1:5] |>
  kable()
```

| scale | description                       | n_items | n_levels | alpha |
|:------|:----------------------------------|--------:|---------:|------:|
| PHQ9  | Depression, PHQ-9-like            |       9 |        4 |  0.89 |
| GAD7  | Generalised anxiety, GAD-7-like   |       7 |        4 |  0.92 |
| BDI2  | Depression, BDI-II-like           |      21 |        4 |  0.91 |
| RSES  | Self-esteem, Rosenberg-like       |      10 |        4 |  0.88 |
| PSS10 | Perceived stress, PSS-10-like     |      10 |        5 |  0.85 |
| SWLS  | Satisfaction with life, SWLS-like |       5 |        7 |  0.87 |
| BFIE  | Extraversion, BFI-like            |       8 |        5 |  0.86 |

``` r


dat_q <- truffle_likert(scales = c("PHQ9", "RSES"),
                        n_per_condition = 80,
                        approx_d_between_groups = c(-0.4, 0.3),
                        seed = 42)

truffle_key(dat_q)$items |>
  filter(reversed) |>
  kable()
```

| item       | scale | reversed |
|:-----------|:------|:---------|
| RSES_item2 | RSES  | TRUE     |
| RSES_item5 | RSES  | TRUE     |
| RSES_item6 | RSES  | TRUE     |
| RSES_item8 | RSES  | TRUE     |
| RSES_item9 | RSES  | TRUE     |

### Covariates and null effects

`truffle_demographics(age_r = ...)` assigns ages so that age correlates
with a scale’s sum score, giving students a covariate to adjust for.
`p_null` in
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
gives each scale a chance of having no effect at all, so students cannot
assume there is always something to find. Both are recorded in the
answer key.

``` r

dat_cov <- truffle_likert(n_items = c(5, 5),
                          n_per_condition = 100,
                          p_null = 0.5,
                          seed = 1) |>
  truffle_demographics(age_r = c(X1 = 0.3))

truffle_key(dat_cov)$targets |>
  kable()
```

| scale | prefix  | n_items | n_levels | alpha | approx_d |
|:------|:--------|--------:|---------:|------:|---------:|
| X1    | X1_item |       5 |        7 |   0.7 |        0 |
| X2    | X2_item |       5 |        7 |   0.7 |        0 |

``` r


truffle_key(dat_cov)$covariates |>
  kable(digits = 2)
```

| covariate | scale | target_r | observed_r |
|:----------|:------|---------:|-----------:|
| age       | X1    |      0.3 |       0.29 |

### Floor and ceiling effects

`response_shift` moves all responses on a scale up or down before they
are cut into response options, giving the floor and ceiling effects and
skewed distributions common for, e.g., symptom questionnaires in
community samples. The latent effect is unchanged, but the observed
effect can be attenuated.

``` r

dat_floor <- truffle_likert(n_items = 5, n_levels = 4,
                            n_per_condition = 200,
                            response_shift = -1.5,
                            seed = 1)

table(dat_floor$X1_item1)
#> 
#>   1   2   3   4 
#> 265 105  25   5

truffle_key(dat_floor)$results[, c("scale", "d", "p")] |>
  kable(digits = 2)
```

| scale |    d |   p |
|:------|-----:|----:|
| X1    | 0.35 |   0 |

### Pre-post and mixed designs

[`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
measures every scale twice. With one condition it is a pre-post design;
with two or more it is a mixed design (e.g., a 2 x 2 randomized
controlled trial), where `approx_d_change` is the condition-by-time
interaction. The data are in wide format, so students may need to
reshape them.

``` r

dat_rct <- truffle_prepost(n_per_condition = 60,
                           n_items = 4,
                           approx_d_change = 0.6,
                           r_prepost = 0.6,
                           seed = 1)

names(dat_rct)
#>  [1] "id"            "condition"     "X1_item1_pre"  "X1_item2_pre" 
#>  [5] "X1_item3_pre"  "X1_item4_pre"  "X1_item1_post" "X1_item2_post"
#>  [9] "X1_item3_post" "X1_item4_post"

truffle_key(dat_rct)$results[, c("scale", "mean_control_pre", "mean_control_post",
                                 "mean_treatment_pre", "mean_treatment_post",
                                 "d", "p")] |>
  kable(digits = 2)
```

| scale | mean_control_pre | mean_control_post | mean_treatment_pre | mean_treatment_post | d | p |
|:---|---:|---:|---:|---:|---:|---:|
| X1 | 16.22 | 16.18 | 15.08 | 18.22 | 0.64 | 0 |

### Trial-level reaction times

[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)
simulates a reaction time task (e.g., Stroop) at the level of single
trials, with errors, anticipations and lapses of attention. The answer
depends on how trials are excluded and aggregated, and the key gives the
results for three common pipelines.

``` r

dat_rt <- truffle_rt_trials(n_participants = 40, n_trials = 60, seed = 1)

head(dat_rt)
#>   id trial   condition  rt correct
#> 1  1     1 incongruent 778       0
#> 2  1     2   congruent 721       0
#> 3  1     3 incongruent 600       1
#> 4  1     4   congruent 751       1
#> 5  1     5 incongruent 621       1
#> 6  1     6 incongruent 554       1

truffle_key(dat_rt)$results[, c("pipeline", "n_trials", "effect_ms", "d_z", "p")] |>
  kable(digits = 2)
```

| pipeline                    | n_trials | effect_ms |  d_z |    p |
|:----------------------------|---------:|----------:|-----:|-----:|
| all trials                  |     4800 |     33.18 | 0.28 | 0.09 |
| correct trials              |     4573 |     28.39 | 0.22 | 0.16 |
| correct trials, 150-2500 ms |     4477 |     55.02 | 1.40 | 0.00 |
