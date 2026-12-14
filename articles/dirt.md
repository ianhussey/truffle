# Add dirt

The `dirt_` functions bury a clean dataset in the data-processing
problems that real studies produce. Each function adds one kind of mess,
and most have options that make it more realistic or draw it at random
for each dataset.
[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
applies a sensible mix at one of three difficulties, which is what
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
uses (see
[`vignette("truffle", package = "truffle")`](https://ianhussey.github.io/truffle/articles/truffle.md)).

``` r

library(truffle)
library(dplyr)
library(knitr)
```

## Catalog of dirt

The table lists every kind of dirt, what it trains students to do, and
the lowest difficulty of
[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
(and so of
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md))
that includes it. Dirt marked “not in presets” is available for
exercises you build yourself. Reaction-time data from
[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)
get their own preset dirt (see
[`?dirt_preset`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)).

| Function | What it does | What students practice | Preset |
|:---|:---|:---|:---|
| [`dirt_colnames()`](https://ianhussey.github.io/truffle/reference/dirt_colnames.md) | Column names with spaces, capitals, symbols and typos, or as in a platform export | Renaming columns; reading a codebook | easy |
| [`dirt_demographics()`](https://ianhussey.github.io/truffle/reference/dirt_demographics.md) | Misspelled and inconsistently coded gender; age with typos, text and birth years | Recoding categories; parsing and checking numbers | easy (random codings from medium) |
| [`dirt_impossible_values()`](https://ianhussey.github.io/truffle/reference/dirt_impossible_values.md) | Out-of-range values in Likert items (e.g., 0, 8, 77, 99 on a 1-7 scale) | Range checks; setting impossible values to missing | easy (varied values from medium) |
| [`dirt_missingness()`](https://ianhussey.github.io/truffle/reference/dirt_missingness.md) | Missing values written as `-99`, `""`, `"missing"` and other codes; optionally missing not at random | Declaring missing codes on import; thinking about why data are missing | easy (MNAR at hard) |
| [`dirt_duplicates()`](https://ianhussey.github.io/truffle/reference/dirt_duplicates.md) | Exact duplicates, near-duplicate resubmissions and partial (abandoned) attempts | Finding and resolving duplicate participants | easy (near at medium, partial at hard) |
| [`dirt_dates()`](https://ianhussey.github.io/truffle/reference/dirt_dates.md) | Dates in several formats; ambiguous day/month order, out-of-window dates, timezone shifts | Parsing dates; checking against the study period | medium (ambiguous and out-of-window at hard) |
| [`dirt_numbers()`](https://ianhussey.github.io/truffle/reference/dirt_numbers.md) | Numbers as text with thousands separators and units, some in seconds, approximate (`"~1200"`) or as ranges | Parsing numbers; harmonizing units | medium |
| [`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md) | Straight-lining, midpoint, alternating and random responders | Detecting careless responding | medium |
| [`dirt_checks()`](https://ianhussey.github.io/truffle/reference/dirt_checks.md) | Attention and manipulation checks, which careless responders mostly fail | Applying preregistered exclusions | medium |
| [`dirt_categories()`](https://ianhussey.github.io/truffle/reference/dirt_categories.md) | Inconsistent labels in a category (`"control "`, `"CONTROL"`, `"cont"`) | Standardizing factor levels | medium |
| [`write_dirty()`](https://ianhussey.github.io/truffle/reference/write_dirty.md) | Notes above the header (medium); semicolons, decimal commas and Latin-1 (hard) | Import options: `skip`, `delim`, `locale` | medium |
| [`dirt_value_labels()`](https://ianhussey.github.io/truffle/reference/dirt_value_labels.md) | Likert responses as text labels (`"Somewhat agree"`) | Recoding labels to numbers in the right order | hard |
| [`dirt_untidy()`](https://ianhussey.github.io/truffle/reference/dirt_untidy.md) | Two variables in one column (e.g., `"24/female"`, `treatment_female`) | Separating columns | hard |
| [`dirt_test_rows()`](https://ianhussey.github.io/truffle/reference/dirt_test_rows.md) | Rows the researchers left behind when testing the survey | Excluding non-participants | hard |
| [`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md) | Notes and dates above the column names | Skipping lines on import | not in presets |
| [`dirt_survey_export()`](https://ianhussey.github.io/truffle/reference/dirt_survey_export.md) | Metadata columns, preview rows, unfinished responses and extra header rows | Cleaning survey-platform exports | not in presets |
| [`dirt_long()`](https://ianhussey.github.io/truffle/reference/dirt_long.md) | Items in long format, one row per participant and item | Reshaping to wide | not in presets |
| [`dirt_split()`](https://ianhussey.github.io/truffle/reference/dirt_split.md) | Demographics in a separate table, with ids written differently | Joining tables; matching ids | not in presets |
| [`dirt_free_text()`](https://ianhussey.github.io/truffle/reference/dirt_free_text.md) | A comments column with commas, quotes, line breaks and accents | Reading quoted fields; encodings | not in presets |
| [`dirt_pii()`](https://ianhussey.github.io/truffle/reference/dirt_pii.md) | Fictional names, emails and IP addresses | Removing personal data before sharing | not in presets |

[`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)
collects what each step did, for the instructor.

## Add dirt step by step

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

## Helpers for students: snuffle functions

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
