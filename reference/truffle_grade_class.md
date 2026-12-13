# Grade a Whole Class at Once

Grades every student's cleaned data against their own version of an
exercise (from `truffle_exercise(student_ids = )`) with
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md),
and returns one row and one score per student.

## Usage

``` r
truffle_grade_class(
  submissions,
  exercises,
  read = NULL,
  pattern = "\\.(csv|tsv|rds)$",
  ...
)
```

## Arguments

- submissions:

  A folder of submissions (see Details), or a named list of data frames,
  named by student id.

- exercises:

  The exercises: the named list returned by
  `truffle_exercise(student_ids = )`, or the `instructor` folder that it
  wrote (with one subfolder per student holding `exercise.rds`).

- read:

  Function to read one submission file into a data frame. Default:
  [`utils::read.csv()`](https://rdrr.io/r/utils/read.table.html) for
  `.csv` and `.tsv` files (with `check.names = FALSE`), and
  [`readRDS()`](https://rdrr.io/r/base/readRDS.html) for `.rds` files.

- pattern:

  Regular expression for the submission files in a folder. Default
  `"\\\\.(csv|tsv|rds)$"`.

- ...:

  Further arguments passed to
  [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md),
  e.g. `tolerance`.

## Value

A data frame with one row per student: `student`, `file` (the name of
the submission file, if any), the shares `rows`, `columns`, `cells` and
`results`, the `score` (0 to 100), the counts `missing_rows`,
`extra_rows`, `duplicated_rows` and `wrong_cells`, and a `note` (e.g.,
"no submission"). Its attribute `"grades"` holds each student's full
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
report.

## Details

Submissions are matched to students by id. In a folder, a student's file
is one whose name contains the id as a separate word (e.g., `anna.csv`,
`anna_cleaned.csv` or `cleaned-anna.csv` for `anna`), or the only data
file in a subfolder named after the id (`anna/cleaned.csv`). Ids are
matched ignoring case. A student with no file, or more than one, gets a
note instead of a score. Rename the columns to the names in the codebook
before submitting: columns are matched by name.

The score is a rough guide for the instructor, not a mark: the mean of
four shares, each from 0 to 1, times 100.

- `rows`:

  1 minus the share of rows that are missing, extra or duplicated,
  relative to the solution's number of rows (at least 0).

- `columns`:

  the share of the solution's columns (other than the id) that are
  present.

- `cells`:

  the share of compared cells that match the solution (values set to
  `NA` where the solution has a value count as half right, because that
  can be a defensible choice).

- `results`:

  the share of the main results (see
  [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md))
  within 2% of the correct value (or 0.02 for values below 1). Left out
  when there are no results to compare.

## See also

[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md),
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)

## Examples

``` r
exs <- truffle_exercise(n_per_condition = 30, seed = 1,
                        student_ids = c("anna", "ben", "chloe"))

# anna hands in the solution, ben the dirty data with the names fixed,
# chloe nothing
ben <- exs$ben$dirty
map <- dirt_log(exs$ben)$name_map
names(ben) <- map$old[match(names(ben), map$new)]
subs <- list(anna = exs$anna$solution, ben = ben)
truffle_grade_class(subs, exs)
#>   student file  rows columns cells results score missing_rows extra_rows
#> 1    anna <NA> 1.000       1  1.00       1 100.0            0          0
#> 2     ben <NA> 0.967       1  0.94       0  72.7            0          0
#> 3   chloe <NA>    NA      NA    NA      NA    NA           NA         NA
#>   duplicated_rows wrong_cells          note
#> 1               0           0              
#> 2               2          11              
#> 3              NA          NA no submission

# the same from files
dir <- file.path(tempdir(), "submissions")
dir.create(dir)
write.csv(subs$anna, file.path(dir, "anna_cleaned.csv"), row.names = FALSE)
write.csv(subs$ben, file.path(dir, "Ben.csv"), row.names = FALSE)
grades <- truffle_grade_class(dir, exs)
grades[c("student", "file", "score", "note")]
#>   student             file score          note
#> 1    anna anna_cleaned.csv 100.0              
#> 2     ben          Ben.csv  72.7              
#> 3   chloe             <NA>    NA no submission
attr(grades, "grades")$ben
#> Rows: 62 rows submitted, 60 expected
#>   duplicated ids (2): 19, 30
#> Columns:
#>   all correct
#> Values (in shared rows and columns):
#>    column compared match set_na filled_na wrong
#>       age       60    54      2         0     4
#>    gender       60    53      0         0     7
#>  X1_item1       60    56      0         4     0
#>  X1_item2       60    57      0         3     0
#>  X1_item3       60    58      0         2     0
#>  X1_item4       60    56      0         4     0
#> Results:
#>  scale statistic solution submission difference
#>     X1         n  43.0000    57.0000     14.000
#>     X1         d  -0.7490     0.0954      0.844
#>     X1         t  -2.4500     0.3600      2.810
#>     X1         p   0.0185     0.7210      0.702
#>     X1     alpha   0.8720    -0.0361     -0.909
unlink(dir, recursive = TRUE)
```
