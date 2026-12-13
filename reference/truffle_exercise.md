# Create a Data-Cleaning Exercise

Generates a complete data-cleaning exercise in one call: clean data, a
dirty version from
[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md),
the ideally cleaned solution, the answer key, a written brief and a
codebook. Optionally writes the files to a folder, keeping what students
get apart from what the instructor keeps (see `dir`).

## Usage

``` r
truffle_exercise(
  design = c("between", "crosssectional", "prepost", "rt"),
  n_per_condition = 60,
  difficulty = c("easy", "medium", "hard"),
  randomize = TRUE,
  student_ids = NULL,
  dir = NULL,
  seed = NULL,
  ...
)
```

## Arguments

- design:

  One of `"between"` (default), `"crosssectional"`, `"prepost"` or
  `"rt"`; see Details.

- n_per_condition:

  Participants per condition. Default 60. For `"crosssectional"`, the
  number of participants; for `"rt"`, the number of participants, who
  each do both conditions.

- difficulty:

  One of `"easy"`, `"medium"` or `"hard"`; see
  [`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md).
  At `"medium"` the file also has note lines above the header; at
  `"hard"` it also uses semicolons, decimal commas and a Latin-1
  encoding.

- randomize:

  Logical. Draw the study parameters at random? If `FALSE`, the exercise
  has one 5-item scale with 7 response options, conditions `"control"`
  and `"treatment"`, and d = 0.5.

- student_ids:

  Optional vector of student ids (e.g., names or numbers). One exercise
  is generated per student, with a seed derived from `seed` and the id.

- dir:

  Optional folder to write the files to, created if needed. It gets two
  subfolders: `student/`, with only what students get (`data.csv`,
  `brief.md` and `codebook.csv`), and `instructor/`, with the solution
  (`solution.csv`), the answer key (`key.rds`) and the whole exercise
  (`exercise.rds`, for grading with
  [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
  or
  [`truffle_grade_class()`](https://ianhussey.github.io/truffle/reference/truffle_grade_class.md)
  later). With `student_ids`, each of the two has one subfolder per
  student, e.g. `student/anna/` and `instructor/anna/`, so the whole
  `student/` folder can be handed out.

- seed:

  Integer seed. Default `NULL` draws one, which is stored in the result
  so the exercise can be regenerated; the global random state is then
  left as it was after drawing it.

- ...:

  Further arguments passed to the data generator
  ([`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md),
  [`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
  or
  [`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md);
  e.g., `scales = "PHQ9"` or `approx_d_between_groups = 0.3`), which
  override the randomized values.

## Value

A list of class `"truffle_exercise"` with `dirty` (a plain data frame
without attributes, so it carries none of the answers), `solution`,
`key` (see
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)),
`log` (the record of the dirt, see
[`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)),
`brief` (character lines), `codebook` (a data frame), `design`,
`difficulty`, `seed`, `student_id` and `files` (the paths written, if
any). With `student_ids`, a named list of these, one per student. The
brief does not give the seed, because the seed regenerates the solution.

## Details

With `randomize = TRUE` (the default), the study is drawn at random
within sensible limits: the number of scales and items, response
options, reverse-keyed items, condition names, the effect size
(sometimes zero), and (with the dirt) which kinds of dirt appear and how
the file is formatted. So each new seed gives a different exercise, for
repeated practice, and with `student_ids` every student gets their own
version of the same exercise, which can be regenerated from the seed and
the student's id for grading with
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md).

The `design` sets the study:

- `"between"`:

  an experiment with two (sometimes three) conditions and one or two
  questionnaires, from
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md);
  the task ends in comparing the conditions.

- `"crosssectional"`:

  a survey with two or three questionnaires and no conditions, from
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md);
  the task ends in the correlations between the scales.

- `"prepost"`:

  a randomized pre-post (mixed) design with one or two questionnaires
  answered twice, from
  [`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md);
  the task ends in comparing the change between the conditions.

- `"rt"`:

  a within-participants reaction-time experiment with one row per trial,
  from
  [`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md);
  the task ends in the effect of condition on reaction times, after
  excluding error trials and implausible reaction times.

Demographics from
[`truffle_demographics()`](https://ianhussey.github.io/truffle/reference/truffle_demographics.md)
are added to all designs except `"rt"`.

## See also

[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
to grade a cleaned dataset;
[`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md).

## Examples

``` r
ex <- truffle_exercise(n_per_condition = 40, difficulty = "medium", seed = 1)
ex
#> <truffle exercise> design: between, difficulty: medium, seed: 1
#>   dirty: 85 rows x 16 columns; solution: 65 rows x 13 columns
#> Use $dirty, $brief, $codebook; grade with truffle_grade(cleaned, x).
head(ex$dirty)
#>   id 0 age v2   gender condition X1_item1 X1_item2 attentionCheck1 X1_item3
#> 1  1       44 weiblich   control        4     <NA>               7        5
#> 2  2       38 weiblich      cont        5        5               7        6
#> 3  3       33 weiblich   control        5        5               7        4
#> 4  3       33 weiblich   control        5        5               7        4
#> 5  4       24 weiblich   control        5        4               7        4
#> 6  5       42 männlich   control        4        6               7        5
#>   #X1 ite m4 * X1_item5 X1_item6 attention_check_2 X1_item7 completion_time
#> 1            6        1        7                 4        2      346,000 ms
#> 2            4        4        5                 4        4      446,000 ms
#> 3            4        6        5                 4        4    1,277,000 ms
#> 4            4        6        5                 4        4    1,277,000 ms
#> 5            3        4        4                 4        4      ~770000 ms
#> 6            4        3        5                 4      999      612,000 ms
#>          date manipulation_check
#> 1 05 Jun 2024            control
#> 2  09.01.2022            control
#> 3  25/09/2023            control
#> 4  25/09/2023            control
#> 5  27.04.2024            control
#> 6  18.06.2025            control
ex$codebook
#>              variable                        description
#> 1                  id                     Participant id
#> 2                 age                       Age in years
#> 3              gender                             Gender
#> 4           condition             Experimental condition
#> 5            X1_item1                   Item of scale X1
#> 6            X1_item2                   Item of scale X1
#> 7            X1_item3                   Item of scale X1
#> 8            X1_item4                   Item of scale X1
#> 9            X1_item5    Item of scale X1, reverse-keyed
#> 10           X1_item6                   Item of scale X1
#> 11           X1_item7                   Item of scale X1
#> 12    completion_time        Time to complete the survey
#> 13               date              Date of participation
#> 14  attention_check_1 Attention check: "Please select 7"
#> 15  attention_check_2 Attention check: "Please select 4"
#> 16 manipulation_check       Which condition were you in?
#>                                         values
#> 1                         whole number, unique
#> 2                                     18 to 45
#> 3                      male, female, nonbinary
#> 4                           control, treatment
#> 5  1 (strongly disagree) to 7 (strongly agree)
#> 6  1 (strongly disagree) to 7 (strongly agree)
#> 7  1 (strongly disagree) to 7 (strongly agree)
#> 8  1 (strongly disagree) to 7 (strongly agree)
#> 9  1 (strongly disagree) to 7 (strongly agree)
#> 10 1 (strongly disagree) to 7 (strongly agree)
#> 11 1 (strongly disagree) to 7 (strongly agree)
#> 12                                milliseconds
#> 13                    2022-01-01 to 2025-12-31
#> 14            exclude participants who did not
#> 15            exclude participants who did not
#> 16   exclude participants who answered wrongly

# other designs
pp <- truffle_exercise("prepost", n_per_condition = 30, seed = 1)
cat(pp$brief, sep = "\n")
#> # Data-cleaning exercise
#> 
#> Participants were randomly assigned to one of 2 conditions (control, treatment) and answered 1 questionnaire (X1 with 7 items) twice: before (pre) and after (post) the intervention.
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
#> 7. Compute the sum score of each scale (X1) at each time point, and compare the change from pre to post between the conditions.
rt <- truffle_exercise("rt", n_per_condition = 20, seed = 1)
head(rt$dirty)
#>   id trial condition  Rt correct
#> 1  1     1     valid 855       1
#> 2  1     2   invalid 674       1
#> 3  1     3   invalid 909       1
#> 4  1     4   invalid 644       1
#> 5  1     5     valid 580       1
#> 6  1     6   invalid 842       1

# one version per student, written to a folder
dir <- file.path(tempdir(), "exercise")
exs <- truffle_exercise(n_per_condition = 40, seed = 1,
                        student_ids = c("anna", "ben"), dir = dir)
list.files(dir, recursive = TRUE)  # hand out only dir/student/
#>  [1] "instructor/anna/exercise.rds" "instructor/anna/key.rds"     
#>  [3] "instructor/anna/solution.csv" "instructor/ben/exercise.rds" 
#>  [5] "instructor/ben/key.rds"       "instructor/ben/solution.csv" 
#>  [7] "student/anna/brief.md"        "student/anna/codebook.csv"   
#>  [9] "student/anna/data.csv"        "student/ben/brief.md"        
#> [11] "student/ben/codebook.csv"     "student/ben/data.csv"        
unlink(dir, recursive = TRUE)
```
