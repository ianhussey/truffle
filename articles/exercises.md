# Exercises and grading

``` r

library(truffle)
```

The `truffle_` and `dirt_` functions give fine control over a dataset.
For teaching, three functions put them together:

- [`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
  applies a sensible chain of dirt at one of three difficulties
  (`"easy"`, `"medium"`, `"hard"`).
- [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
  makes a whole exercise in one call: the dirty data, a brief, a
  codebook, the ideally cleaned solution and the answer key, for a
  between-subjects, cross-sectional, pre-post or reaction-time study. It
  can write the student’s files to a folder, and make a different
  version for every student.
- [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
  compares a student’s cleaned data with the solution.

## Make an exercise

``` r

dir <- file.path(tempdir(), "practice")
ex <- truffle_exercise(n_per_condition = 50, difficulty = "easy",
                       seed = 2024, dir = dir)
ex
#> <truffle exercise> design: between, difficulty: easy, seed: 2024
#>   dirty: 103 rows x 20 columns; solution: 100 rows x 20 columns
#>   for students: /tmp/RtmpxlTt3F/practice/student/data.csv, /tmp/RtmpxlTt3F/practice/student/brief.md, /tmp/RtmpxlTt3F/practice/student/codebook.csv 
#>   for the instructor: /tmp/RtmpxlTt3F/practice/instructor/solution.csv, /tmp/RtmpxlTt3F/practice/instructor/key.rds, /tmp/RtmpxlTt3F/practice/instructor/exercise.rds 
#> Use $dirty, $brief, $codebook; grade with truffle_grade(cleaned, x).
list.files(dir, recursive = TRUE)
#> [1] "instructor/exercise.rds" "instructor/key.rds"     
#> [3] "instructor/solution.csv" "student/brief.md"       
#> [5] "student/codebook.csv"    "student/data.csv"
```

The `student` folder holds everything the students get: `data.csv`,
`brief.md` and `codebook.csv`. The `instructor` folder holds the
solution, the answer key and the whole exercise (`exercise.rds`); keep
it to yourself. The answers are not hidden anywhere in the student
files: `ex$dirty` and `data.csv` are plain data, and the brief does not
give the seed (which would regenerate the solution). The record of the
dirt is in `ex$log` (or `dirt_log(ex)`).

``` r

cat(ex$brief, sep = "\n")
#> # Data-cleaning exercise
#> 
#> Participants were randomly assigned to one of 2 conditions (placebo, drug) and answered 2 questionnaires (X1 with 8 items; X2 with 8 items).
#> The data are messy. Clean them so that they match the codebook, then analyze them.
#> 
#> Difficulty: easy.
#> 
#> ## Steps
#> 
#> 1. Import the data file. Check that every row and column was read correctly.
#> 2. Give the columns the names in the codebook.
#> 3. Remove duplicated participants and any rows that are not real participants.
#> 4. Recode the demographics (age, gender) to clean values.
#> 5. Recode values that are impossible or that code missing data as NA.
#> 6. Check that every item has the range given in the codebook.
#> 7. Compute the sum score of each scale (X1, X2) and compare the conditions (Cohen's d and a t-test).
ex$codebook
#>     variable            description                                      values
#> 1         id         Participant id                        whole number, unique
#> 2        age           Age in years                                    18 to 45
#> 3     gender                 Gender                     male, female, nonbinary
#> 4  condition Experimental condition                               placebo, drug
#> 5   X1_item1       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 6   X1_item2       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 7   X1_item3       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 8   X1_item4       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 9   X1_item5       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 10  X1_item6       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 11  X1_item7       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 12  X1_item8       Item of scale X1 1 (strongly disagree) to 5 (strongly agree)
#> 13  X2_item1       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
#> 14  X2_item2       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
#> 15  X2_item3       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
#> 16  X2_item4       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
#> 17  X2_item5       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
#> 18  X2_item6       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
#> 19  X2_item7       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
#> 20  X2_item8       Item of scale X2 1 (strongly disagree) to 5 (strongly agree)
```

With `randomize = TRUE` (the default) each seed gives a different study:
the number of scales and items, response options, condition names,
effect sizes (sometimes zero), and which kinds of dirt appear are drawn
at random. So a student can practice on as many exercises as they like,
and a cleaning script written for one exercise will not simply solve the
next.

For a class, `student_ids` gives every student their own version, each
with its own seed derived from the exercise seed and the student’s id,
so it can be regenerated later for grading:

``` r

truffle_exercise(n_per_condition = 50, difficulty = "medium", seed = 2024,
                 student_ids = c("anna", "ben", "chloe"),
                 dir = "exercise_1")
```

## Grade it

The package deliberately contains no worked solutions, because students
(and their AI tools) would find and reuse them. To see what a report
looks like, grade the dirty data itself, with only the column names
restored:

``` r

attempt <- ex$dirty
map <- dirt_log(ex)$name_map
names(attempt) <- map$old[match(names(attempt), map$new)]
truffle_grade(attempt, ex)
#> Rows: 103 rows submitted, 100 expected
#>   duplicated ids (3): 37, 54, 79
#> Columns:
#>   all correct
#> Values (in shared rows and columns):
#>    column compared match set_na filled_na wrong
#>       age      100    95      1         0     4
#>    gender      100    91      0         0     9
#>  X1_item1      100    98      0         2     0
#>  X1_item2      100    97      0         3     0
#>  X1_item3      100    96      0         4     0
#>  X1_item4      100    96      0         4     0
#>  X1_item5      100    99      0         1     0
#>  X1_item6      100    97      0         3     0
#>  X1_item7      100    96      0         4     0
#>  X1_item8      100    94      0         6     0
#>  X2_item1      100    94      0         6     0
#>  X2_item2      100    97      0         3     0
#>  X2_item3      100    96      0         4     0
#>  X2_item4      100    98      0         2     0
#>  X2_item5      100    98      0         2     0
#>  X2_item6      100    95      0         5     0
#>  X2_item7      100    95      0         5     0
#>  X2_item8      100    94      0         6     0
#> Results:
#>  scale statistic solution submission difference
#>     X1         n 67.00000    91.0000    24.0000
#>     X1         d  0.27100     0.2090    -0.0618
#>     X1         t  1.11000     0.9960    -0.1120
#>     X1         p  0.27200     0.3220     0.0498
#>     X1     alpha  0.82500     0.2120    -0.6140
#>     X2         n 68.00000    95.0000    27.0000
#>     X2         d  0.72000     0.3170    -0.4030
#>     X2         t  2.97000     1.5400    -1.4300
#>     X2         p  0.00416     0.1260     0.1220
#>     X2     alpha  0.81800    -0.0468    -0.8650
```

The report lists participants that are missing or should have been
excluded, missing and extra columns, and for each column the cells that
are wrong. Values set to `NA` where the solution has a value are counted
separately, because that can be a defensible choice, e.g. for an age
recorded in the wrong column that cannot be recovered with confidence.
Finally, it compares the main results (sum scores computed from the
answer key, Cohen’s d, the t-test and Cronbach’s alpha) with those from
the solution.

To grade a student’s cleaned file later, read the exercise back from the
`instructor` folder. Regenerating it from the seed also works, but the
same seed gives the same data only with the same versions of truffle and
lavaan (recorded in the answer key as `versions`), so keep the
`instructor` folder:

``` r

ex <- readRDS("exercise_1/instructor/anna/exercise.rds")
truffle_grade(readr::read_csv("anna_cleaned.csv"), ex)
```

[`truffle_grade_class()`](https://ianhussey.github.io/truffle/reference/truffle_grade_class.md)
grades a whole class at once. Put the cleaned files in one folder, with
the student’s id in each file name (e.g., `anna_cleaned.csv`) or in a
subfolder per student, and it returns one row per student with the
shares of correct rows, columns, cells and results, a score from 0 to
100 as a rough guide, and a note for missing or unreadable files:

``` r

grades <- truffle_grade_class("submissions", "exercise_1/instructor")
grades
attr(grades, "grades")$anna   # anna's full report
```

## Other study designs

The default exercise is a between-subjects experiment. `design` gives
three more, each with its own brief and codebook, and dirt that suits
it:

- `"crosssectional"`: a survey with two or three questionnaires and no
  conditions. The analysis is the correlations between the scales.
- `"prepost"`: a randomized pre-post (mixed) design, with each
  questionnaire answered before and after the intervention. The analysis
  compares the change between the conditions.
- `"rt"`: a reaction-time experiment with one row per trial. The dirt is
  in the reaction times (units, values in seconds, missing-value codes,
  impossible values), the accuracy coding, the condition labels,
  duplicated trials and, at `"hard"`, a pilot participant left in the
  data. Error trials and implausible reaction times stay in the cleaned
  data: excluding them is part of the analysis.

``` r

rt <- truffle_exercise("rt", n_per_condition = 30, difficulty = "medium",
                       seed = 2024)
head(rt$dirty)
#>   0 id_old trial condition     rt correct
#> 1        1     1    repeat 614 ms       1
#> 2        1     2    switch 927 ms       1
#> 3        1     3    repeat 571 ms       1
#> 4        1     4    switch 605 ms       1
#> 5        1     5    switch 591 ms       1
#> 6        1     6    switch 921 ms       1
cat(rt$brief, sep = "\n")
#> # Data-cleaning exercise
#> 
#> Each participant did 30 trials in each of two conditions (repeat, switch), in random order. There is one row per trial.
#> The data are messy. Clean them so that they match the codebook, then analyze them.
#> 
#> Difficulty: medium.
#> 
#> ## Steps
#> 
#> 1. Import the data file. Check that every row and column was read correctly.
#> 2. Give the columns the names in the codebook.
#> 3. Remove duplicated trials and any rows that are not from real participants.
#> 4. Recode reaction times to numbers in milliseconds, and recode values that are impossible or that code missing data as NA.
#> 5. Keep every real trial in the cleaned data, including errors and very fast or slow responses.
#> 6. Harmonize the condition labels and recode accuracy to 1 (correct) and 0 (error).
#> 7. For the analysis, use correct trials with reaction times from 150 to 2500 ms. Compute each participant's mean reaction time per condition and compare the conditions (switch minus repeat) with a paired t-test and Cohen's d_z.
```

[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
matches trial-level data by participant and trial, and compares the
effect on correct trials between 150 and 2500 ms:

``` r

attempt <- rt$dirty
map <- dirt_log(rt)$name_map
names(attempt) <- map$old[match(names(attempt), map$new)]
truffle_grade(attempt, rt)
#> Rows: 1827 rows submitted, 1800 expected
#>   duplicated ids (27): 2/33, 4/56, 5/9, 5/14, 5/33, 9/12, 14/1, 14/53, 14/58, 15/40, ...
#> Columns:
#>   all correct
#> Values (in shared rows and columns):
#>     column compared match set_na filled_na wrong
#>  condition     1800  1759      0         0    41
#>         rt     1800    41   1743        16     0
#>    correct     1800  1320    480         0     0
#> Results:
#>  scale      statistic solution submission difference
#>     rt n_participants 3.00e+01     2.0000    -28.000
#>     rt      effect_ms 6.25e+01   -17.5000    -80.000
#>     rt            d_z 1.46e+00    -0.0617     -1.520
#>     rt              t 7.98e+00    -0.0873     -8.070
#>     rt              p 8.42e-09     0.9450      0.945
```

## Harder exercises

At `"medium"`, the data also contain careless responders, attention and
manipulation checks (which the codebook explains), inconsistent
condition labels, near-duplicates, completion times with mixed units and
formats, dates in several formats, and dirt drawn at random per dataset.
The file has a few lines of notes above the header. At `"hard"`, missing
data are not missing at random, condition and gender are merged into one
column, some items are given as text labels, researcher test rows are
left in, and the file uses semicolons, decimal commas and the Latin-1
encoding.

[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
applies the same dirt to any dataset from
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
or
[`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
(and its reaction-time dirt to data from
[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)),
and keeps the ideally cleaned version in its `"solution"` attribute:

``` r

dat <- truffle_likert(n_per_condition = 40, n_items = 5, seed = 1) |>
  truffle_demographics()
messy <- dirt_preset(dat, "hard", seed = 1)
names(messy)
#>  [1] "id"                 "Age"                "condition_gender"  
#>  [4] "X1_item1"           "attention_chck_1"   "X1_item2"          
#>  [7] "X1_item3"           "attention_check_2"  "x1Ite4"            
#> [10] "X1_item5"           "completion_time"    "0 date v2"         
#> [13] "manipulation_check"
solution <- attr(messy, "solution")
attr(solution, "excluded_ids")
#>  [1] 16 19 34 35 44 47 52 57 64 69 74
```
