# Running an exercise with a class

``` r

library(truffle)
```

This article follows one exercise through a course: give every student
their own version, hand out the right files, keep the answers private,
and grade everyone at once.
[`vignette("truffle", package = "truffle")`](https://ianhussey.github.io/truffle/articles/truffle.md)
covers a single exercise.

## One version per student

With `student_ids`,
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
makes a different version of the same exercise for every student. All
versions share the design and difficulty, but each has its own data,
scales, effect sizes and dirt, so students can help each other without
copying answers. Each version’s seed is derived from the exercise seed
and the student’s id.

``` r

dir <- file.path(tempdir(), "exercise_1")
exs <- truffle_exercise(n_per_condition = 30, difficulty = "medium",
                        seed = 81623947,
                        student_ids = c("anna", "ben", "chloe"),
                        dir = dir)
list.files(dir, recursive = TRUE)
#>  [1] "instructor/anna/exercise.rds"  "instructor/anna/key.rds"      
#>  [3] "instructor/anna/solution.csv"  "instructor/ben/exercise.rds"  
#>  [5] "instructor/ben/key.rds"        "instructor/ben/solution.csv"  
#>  [7] "instructor/chloe/exercise.rds" "instructor/chloe/key.rds"     
#>  [9] "instructor/chloe/solution.csv" "student/anna/brief.md"        
#> [11] "student/anna/codebook.csv"     "student/anna/data.csv"        
#> [13] "student/ben/brief.md"          "student/ben/codebook.csv"     
#> [15] "student/ben/data.csv"          "student/chloe/brief.md"       
#> [17] "student/chloe/codebook.csv"    "student/chloe/data.csv"
```

Without `student_ids`, everyone who uses the same seed gets the same
data, which suits a demonstration in class or work in pairs. For
practice at home, students can run
[`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
themselves: each new seed is a new study, with no solution files they
could not have made themselves.

## What to hand out

Give each student their own `student/<id>/` folder: `data.csv`,
`brief.md` and `codebook.csv`. Upload these folders (or zip them one by
one) to your learning platform. The `instructor/` folder holds each
version’s solution, answer key and the whole exercise object
(`exercise.rds`). Never put it, or a zip of the whole `exercise_1/`
folder, where students can reach it.

`brief.md` is a starting point: edit it to add your course’s rules, a
deadline, or how to submit. If you change what counts as correct
cleaning (for example, a different exclusion rule), grade by hand or
adjust the solution to match, because
[`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
compares against the solution as written.

## Keeping the answers private

The package contains no worked solutions, and nothing in the student
files reveals the answer: the data are plain data, and the brief and
codebook do not include the seed. The seed is what needs protecting.
Because truffle is public, anyone who knows the exercise seed and a
student’s id can regenerate that student’s solution. So:

- use a seed that is hard to guess (not `1`, `123` or the year), and
  keep it out of the brief, the course website and shared scripts;
- keep the `instructor/` folder, which records the seeds, off shared
  drives that students can read;
- use a new seed for each exercise and each year.

## Collect and grade

Ask students to save their cleaned data with the column names from the
codebook, and to put their id in the file name (e.g.,
`anna_cleaned.csv`). Put all submissions in one folder, then grade them
against the `instructor` folder. Here two students hand in the dirty
data with only the column names fixed, and one hands in nothing:

``` r

subs <- file.path(tempdir(), "submissions")
dir.create(subs, showWarnings = FALSE)
for (id in c("anna", "ben")) {
  attempt <- exs[[id]]$dirty
  map <- dirt_log(exs[[id]])$name_map
  names(attempt) <- map$old[match(names(attempt), map$new)]
  write.csv(attempt, file.path(subs, paste0(id, "_cleaned.csv")),
            row.names = FALSE)
}

grades <- truffle_grade_class(subs, file.path(dir, "instructor"))
grades
#>   student             file  rows columns cells results score missing_rows
#> 1    anna anna_cleaned.csv 0.667       1 0.853     0.2  68.0            0
#> 2     ben  ben_cleaned.csv 0.720       1 0.867     0.0  64.7            0
#> 3   chloe             <NA>    NA      NA    NA      NA    NA           NA
#>   extra_rows duplicated_rows wrong_cells          note
#> 1         12               4          50              
#> 2         10               4          52              
#> 3         NA              NA          NA no submission
```

The `score` (0 to 100) is a rough guide, not a mark: the mean of the
shares of correct rows, columns, cells and main results (see
[`?truffle_grade_class`](https://ianhussey.github.io/truffle/reference/truffle_grade_class.md)).
Each student’s full report shows what went wrong, which is the useful
part for feedback:

``` r

attr(grades, "grades")$anna
#> Rows: 64 rows submitted, 48 expected
#>   extra (should have been excluded?) (12): 10, 12, 17, 23, 27, 31, 35, 38, 39, 44, ...
#>   duplicated ids (4): 11, 26, 57, 60
#> Columns:
#>   extra: attention_check_2, attention_check_1, manipulation_check 
#> Values (in shared rows and columns):
#>           column compared match set_na filled_na wrong
#>              age       48    43      3         0     2
#>           gender       48     0      0         0    48
#>         X1_item1       48    47      0         1     0
#>         X1_item3       48    47      0         1     0
#>         X1_item4       48    46      0         2     0
#>         X1_item5       48    46      0         2     0
#>         X1_item6       48    47      0         1     0
#>         X2_item2       48    47      0         1     0
#>         X2_item3       48    44      0         4     0
#>         X2_item4       48    46      0         2     0
#>  completion_time       48     0     48         0     0
#>             date       48     1     47         0     0
#> Results:
#>  scale statistic solution submission difference
#>     X1         n   34.000    54.0000   20.00000
#>     X1         d   -0.244    -0.2000    0.04460
#>     X1         t   -0.711    -0.7050    0.00564
#>     X1         p    0.482     0.4840    0.00176
#>     X1     alpha    0.772    -0.0235   -0.79600
#>     X2         n   35.000    56.0000   21.00000
#>     X2         d    0.266    -0.4300   -0.69600
#>     X2         t    0.787    -1.5300   -2.32000
#>     X2         p    0.437     0.1330   -0.30400
#>     X2     alpha    0.795    -0.0571   -0.85200
```

To keep a record, or to import the scores into a gradebook, write the
table out with `write.csv(grades, "grades.csv", row.names = FALSE)`.

## Reproducibility

An exercise can be regenerated from its seed, but the same seed gives
the same data only with the same versions of truffle and lavaan, which
the answer key records:

``` r

exs$anna$key$versions
#>        R  truffle   lavaan 
#>  "4.6.2" "0.9.14"  "0.7.4"
```

So keep the `instructor/` folder for as long as you may need to grade or
regrade, rather than relying on regenerating the exercise after an
update.
