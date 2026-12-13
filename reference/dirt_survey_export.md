# Format Data Like a Survey-Platform Export

Formats a dataset the way online survey platforms commonly export
responses:

- metadata columns before the answers: `StartDate`, `EndDate`, `Status`,
  `Progress`, `Duration (in seconds)`, `Finished`, `RecordedDate` and
  `ResponseId`;

- preview rows from the researcher (`Status` is `"Survey Preview"`) at
  the top;

- incomplete responses (`Finished` is `FALSE`, `Progress` below 100,
  later answers missing);

- two extra rows under the column names: the question text and an
  internal question id. These turn every column into text when read
  naively.

Students must skip or drop the extra rows, convert types, and filter out
previews and unfinished responses.

## Usage

``` r
dirt_survey_export(
  .data,
  preview_rows = 2,
  p_incomplete = 0.05,
  start = "2025-03-03",
  header_rows = TRUE,
  labels = NULL,
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- preview_rows:

  Number of preview rows. Default 2.

- p_incomplete:

  Proportion of participants with unfinished responses. Default 0.05.

- start:

  Date of the first response. Default `"2025-03-03"`.

- header_rows:

  Logical. Add the question-text and question-id rows? Default `TRUE`.
  When `TRUE`, all columns are returned as character.

- labels:

  Optional named character vector of question texts per column; others
  get a generated text, as in `dirt_colnames(style = "question")`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

A data frame with the metadata columns followed by the columns of
`.data`. The attribute `"survey_export"` records the preview and
incomplete rows.

## Examples

``` r
dat <- truffle_likert(n_per_condition = 5, n_items = 3, seed = 1)
exp <- dirt_survey_export(dat, p_incomplete = 0.2, seed = 1)
exp[1:5, 1:10]
#>                  StartDate                EndDate                Status
#> 1               Start Date               End Date         Response Type
#> 2 {"ImportId":"startDate"} {"ImportId":"endDate"} {"ImportId":"status"}
#> 3      2025-02-26 23:09:01    2025-02-26 23:09:43        Survey Preview
#> 4      2025-02-26 09:03:07    2025-02-26 09:04:03        Survey Preview
#> 5      2025-03-03 12:19:51    2025-03-03 12:29:34            IP Address
#>                  Progress   Duration (in seconds)                Finished
#> 1                Progress   Duration (in seconds)                Finished
#> 2 {"ImportId":"progress"} {"ImportId":"duration"} {"ImportId":"finished"}
#> 3                     100                      42                    TRUE
#> 4                     100                      56                    TRUE
#> 5                      66                     583                   FALSE
#>                  RecordedDate               ResponseId                  id
#> 1               Recorded Date              Response ID      Participant ID
#> 2 {"ImportId":"recordedDate"} {"ImportId":"_recordId"} {"ImportId":"QID1"}
#> 3         2025-02-26 23:09:43        R_5mypFXfNBsRVNlA                   9
#> 4         2025-02-26 09:04:03        R_yynFWrFnmKQjMnY                   4
#> 5         2025-03-03 12:29:34        R_vYWtTmcM7Vcbrvg                   1
#>                            condition
#> 1 Condition (assigned by the survey)
#> 2                {"ImportId":"QID2"}
#> 3                          treatment
#> 4                            control
#> 5                            control

# write it out and read it back correctly: skip the two extra rows
path <- tempfile(fileext = ".csv")
utils::write.csv(exp, path, row.names = FALSE)
back <- utils::read.csv(path, check.names = FALSE)[-(1:2), ]
unlink(path)
```
