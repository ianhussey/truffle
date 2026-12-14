# truffle

![truffle logo](reference/figures/logo.png)

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.21441764.svg)](https://doi.org/10.5281/zenodo.21441764)

{truffle} is an R package for teaching users to clean, process, and
wrangle data. Documentation: <https://ianhussey.github.io/truffle/>.

It allows you to create datasets with various known effects to be
rediscovered (truffles, via `truffle_` functions), and then create data
processing headaches that have to be solved (dirt, via `dirt_`
functions). Users must then search for truffles among the dirt.

Generated datasets can include demographics variables and item-level
Likert responses. Known effects (truffles) can be buried in the data
including differences in sum-score means between conditions, known
correlations between the different outcomes’ sum-scores, known
Cronbach’s alpha values for each scale, etc.

Data can then be made dirty in several different ways to create common
data processing challenges, such as poorly named columns that disagree
with R, duplicate rows, missingness with irregular codings, mixed date
formats, untidy demographics data with misspellings and erroneous
entries, number columns with comma separators and units, impossible
values beyond the scale range, header rows that disrupt reading data
into R, and untidy columns that contain more than one variable.

Users can then be set the challenge to properly wrangle the dataset to
remove the dirt and uncover the truffle, e.g., to answer questions like
“are there significant differences between groups, and of what effect
size?”

Note that the package is intentionally narrow: it is designed for a
specific use-case in my teaching. The `truffle_` functions generate
between-groups experiments (two or more conditions, equal or unequal
group sizes, optionally with scales modeled on common questionnaires and
age as a covariate) single-group cross-sectional data, pre-post and
mixed designs
([`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md),
e.g. a 2x2 RCT), and trial-level reaction time tasks
([`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)).
`response_shift` adds floor and ceiling effects.

## Five-minute start for instructors

Install the package (see [Installation](#installation)), then make an
exercise. One call gives you a messy dataset with a known answer, a
brief and a codebook for the students, and the cleaned solution and
answer key for you:

``` r

library(truffle)

ex <- truffle_exercise(n_per_condition = 50, difficulty = "medium",
                       seed = 2024, dir = "exercise_1")
```

1.  **Hand out** the `exercise_1/student/` folder (`data.csv`,
    `brief.md` and `codebook.csv`). Keep the `exercise_1/instructor/`
    folder (solution, answer key and the whole exercise) to yourself.
    The student files carry no hidden answers.
2.  **Choose the study design**: `design = "between"` (the default: an
    experiment with two or three conditions), `"crosssectional"` (a
    survey; the task ends in correlations), `"prepost"` (a randomized
    pre-post design) or `"rt"` (a reaction-time experiment with one row
    per trial).
3.  **Choose the difficulty**: `"easy"` (messy demographics, impossible
    values, missing-value codes, duplicates, ruined column names),
    `"medium"` (plus careless responders, attention and manipulation
    checks, mixed date and number formats, and note lines above the
    header) or `"hard"` (plus data missing not at random, merged
    columns, text labels, test rows, and a semicolon-delimited Latin-1
    file with decimal commas).
4.  **Give every student their own version** with
    `student_ids = c("anna", "ben", ...)`. Each new seed is a new study,
    so students can practice as often as they like.
5.  **Grade** a student’s cleaned data against the solution. The report
    lists wrongly kept or dropped rows, missing columns, wrong cells,
    and how far their main results are from the correct ones:

``` r

cleaned <- read.csv("anna_cleaned.csv")
truffle_grade(cleaned, ex)
```

For a class made with `student_ids` (and `dir = "exercise_1"`), put the
cleaned files in one folder, with each student’s id in the file name
(e.g. `anna_cleaned.csv`), and get one row and one score per student:

``` r

truffle_grade_class("submissions", "exercise_1/instructor")
```

Seeds reproduce the same data only with the same versions of truffle and
lavaan (recorded in the answer key as `versions`), so keep the
instructor folder rather than relying on regenerating an exercise later.
The package contains no worked solutions to exercises, so students (and
their AI tools) can’t find and reuse them. See the [Get
started](https://ianhussey.github.io/truffle/articles/truffle.html)
guide and [Running an exercise with a
class](https://ianhussey.github.io/truffle/articles/class.html) for
more.

### Without writing code

The same exercises can be made in a point-and-click app: use it online
at <https://errors.shinyapps.io/truffle/>, or run it on your own
computer with
[`truffle::run_app()`](https://ianhussey.github.io/truffle/reference/run_app.md).

## What is in the package

- `truffle_` functions generate data with known effects: item-level
  Likert data for between-groups, cross-sectional and pre-post designs
  ([`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md),
  [`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)),
  trial-level reaction times
  ([`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)),
  and demographics
  ([`truffle_demographics()`](https://ianhussey.github.io/truffle/reference/truffle_demographics.md)).
  Each attaches an answer key
  ([`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md))
  with the generating parameters and the results a correct analysis
  gives.
- `dirt_` functions add one kind of mess each, and
  [`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
  applies a sensible mix at one of three difficulties.
  [`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)
  records what each step did.
- [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
  and
  [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
  turn these into exercises and grade them.
- `snuffle_` functions help students find the truffles,
  e.g. [`snuffle_sum_scores()`](https://ianhussey.github.io/truffle/reference/snuffle_sum_scores.md).
- [`run_app()`](https://ianhussey.github.io/truffle/reference/run_app.md)
  opens the Shiny app.

All functions follow the same argument conventions (`prop`, `p_*`,
`cols`, `col_pattern`, and `seed` last), described in
[`?truffle`](https://ianhussey.github.io/truffle/reference/truffle-package.md).

## Installation

Once it is on CRAN, you can install truffle with:

``` r

install.packages("truffle")
```

You can install the development version from GitHub with:

``` r

# install.packages("remotes")
remotes::install_github("ianhussey/truffle")
```

## Build your own dataset

The exercises are built from two families of functions, which give fine
control over a dataset. The articles [Generate data with known
effects](https://ianhussey.github.io/truffle/articles/generate.html) and
[Add dirt](https://ianhussey.github.io/truffle/articles/dirt.html) walk
through them, and [Are the effects
right?](https://ianhussey.github.io/truffle/articles/effects.html) shows
how closely the generated effects match the targets.

Generate data for the following experiment design (between groups
factorial design with two groups):

- Item level Likert data (no choice)
- Between subjects experiment (control vs intervention) (2 conditions
  only, but can be renamed)
- Three outcome variables (arbitrary number)
- Known Cronbach’s alpha for each scale (arbitrary number)
- Known number of items per scale (arbitrary number)
- Known number of Likert response options (1:k)
- Known correlations between the latent scale scores
- Known APPROXIMATE Cohen’s d between the two conditions’ latent scale
  scores (arbitrary number, but recovered value will differ due to
  reliability, distortion due to converting continuous data to Likert,
  etc.)

\`\`\`{r} library(truffle) library(knitr) library(kableExtra)

dat_truffle \<- truffle_likert(study_design = “factorial_between2”,
n_per_condition = 5, factors = “X1_latent”, prefixes = “X1_item”, alpha
= .70, n_items = 5, n_levels = 7, approx_d_between_groups = 0.50, seed =
42) \|\> truffle_demographics()

dat_truffle \|\> head(n = 10) \|\> kable() \|\> kable_classic(full_width
= FALSE)


    Output:

    ![](./man/figures/truffle.png)



    Check that the sum scores conform to the predefined properties and that the item level data is approximately normal.

    ```{r}
    truffle_check(dat_truffle)

Every generated dataset carries an answer key with the generating
parameters, the item-to-scale map (including any reverse-keyed items,
see `reverse_items`), and the results a correct analysis of this exact
dataset gives (M, SD, Cohen’s d with CI, t-test, alpha, correlations).

`{r} truffle_key(dat_truffle)$results`

Generate data for the same study but make the demographics data mess,
add missingness, and add impossible values to the item level data.

\`\`\`{r} dat_truffle_and_dirt \<- \# make truffle \## Likert data with
known effects truffle_likert(n_per_condition = 5, factors = “X1_latent”,
prefixes = “X1_item”, alpha = .70, n_items = 5, n_levels = 7,
approx_d_between_groups = 0.50, seed = 42) \|\> \## RT data (no within
or between effects baked in) mutate(completion_time =
truffle_reaction_times(n = n())) \|\> \# add dirt dirt_demographics()
\|\> dirt_impossible_values(prop = .04, replacement_value = 8) \|\>

dirt_numbers(cols = “completion_time”) \|\> dirt_dates(col = “date”)
\|\> dirt_missingness(prop = .05) \|\> dirt_untidy(col = “block_trial”)
\|\> dirt_duplicates(prop = 0.05) \|\> \## move some columns around
before dirt_colnames() makes it hard relocate(date, .after = “id”) \|\>
relocate(completion_time, .after = “id”) \|\> relocate(block_trial,
.after = “id”) \|\> dirt_colnames()

dat_truffle_and_dirt \|\> head(n = 10) \|\> kable() \|\>
kable_classic(full_width = FALSE) \`\`\`

Output:

![](./reference/figures/truffle_and_dirt.png)

  

Applied to a more complex design with three correlated outcomes, with
more participants, and with broken headers, the data is now truly dirty.
Perfect for training students to overcome the sort of data processing
issues they’ll encounter in the real world.

![](./reference/figures/truffle_and_dirt_complex.png)

### More realistic dirt

Most `dirt_` functions have options, off by default, that make the mess
closer to real data and change the answer if it is not cleaned:

- [`dirt_demographics()`](https://ianhussey.github.io/truffle/reference/dirt_demographics.md)
  dirties existing `age` and `gender` columns in place (so the clean
  values are known) and can add age typos and birth years.
- [`dirt_duplicates()`](https://ianhussey.github.io/truffle/reference/dirt_duplicates.md)
  adds near-duplicates (resubmissions with changed answers) and partial
  duplicates (abandoned first attempts), and logs them.
- `dirt_untidy(cols = c("age", "gender"))` merges variables the analysis
  needs into one column.
- [`dirt_dates()`](https://ianhussey.github.io/truffle/reference/dirt_dates.md)
  can add dates outside the study period, ambiguous day/month order and
  timezone shifts across midnight, and records the true dates.
- [`dirt_numbers()`](https://ianhussey.github.io/truffle/reference/dirt_numbers.md)
  can mix formats and units within a column and add approximate values
  and ranges.
- [`dirt_missingness()`](https://ianhussey.github.io/truffle/reference/dirt_missingness.md)
  takes `cols`, supports MAR and MNAR mechanisms, and different missing
  codes per column.
- [`dirt_impossible_values()`](https://ianhussey.github.io/truffle/reference/dirt_impossible_values.md)
  takes `cols`, `seed`, a pool of values, or derives plausible
  out-of-range values from the number of response options.
- [`dirt_colnames()`](https://ianhussey.github.io/truffle/reference/dirt_colnames.md)
  can produce survey-platform names (`Q3_1`) or full question text.
- [`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md),
  [`dirt_checks()`](https://ianhussey.github.io/truffle/reference/dirt_checks.md)
  and
  [`dirt_test_rows()`](https://ianhussey.github.io/truffle/reference/dirt_test_rows.md)
  add careless responders, attention and manipulation checks, and
  researcher test rows, so exclusion decisions change the result.
  `by_condition` concentrates careless responders, impossible values or
  duplicates in one condition.
- [`dirt_categories()`](https://ianhussey.github.io/truffle/reference/dirt_categories.md),
  [`dirt_value_labels()`](https://ianhussey.github.io/truffle/reference/dirt_value_labels.md),
  [`dirt_long()`](https://ianhussey.github.io/truffle/reference/dirt_long.md),
  [`dirt_split()`](https://ianhussey.github.io/truffle/reference/dirt_split.md),
  [`dirt_free_text()`](https://ianhussey.github.io/truffle/reference/dirt_free_text.md),
  [`dirt_pii()`](https://ianhussey.github.io/truffle/reference/dirt_pii.md)
  and
  [`dirt_survey_export()`](https://ianhussey.github.io/truffle/reference/dirt_survey_export.md)
  add inconsistent category labels, text response labels, long format,
  split tables with mismatched ids, free-text comments, (fictional)
  personal information, and survey-platform export quirks.
- Options such as
  `dirt_demographics(gender_coding = "random", typos = "generated")`,
  `dirt_missingness(pool = "random")`, `dirt_dates(n_formats = 3)`,
  `dirt_untidy(pattern = "random")` and
  `dirt_header_rows(headers = "random")` draw different dirt for every
  dataset, so students can practice repeatedly.
  [`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)
  collects what each dirt step did.
- [`write_dirty()`](https://ianhussey.github.io/truffle/reference/write_dirty.md)
  writes files with notes above and below the data, `;` delimiters and
  decimal commas, Latin-1 encoding, a byte order mark or Windows line
  endings.

See [Add dirt](https://ianhussey.github.io/truffle/articles/dirt.html)
for a worked example.

## Existing R packages

Other packages exist to cover some of these features, but none fit mine
and not all in the one place. For example:

Data generation/simulation:

- [{lavaan}](https://lavaan.ugent.be/) : Used internally by {truffle} to
  generate observed variables from latent models, allowing you to
  generate data with specific population Cronbach’s alpha values, M, SD,
  associations, etc. {lavaan} is quite focused on non-experimental
  design. You can generate separate datasets that systematically differ
  in their means, as I have done in {truffle}, but it’s not the most
  common use-case that {lavaan} caters to.
- [{latent2likert}](https://latent2likert.lalovic.io/) : Used internally
  by {truffle} to convert continuous observed variables to Likert with
  minimal distortion.
- [{faux}](https://debruine.github.io/faux/) : Can also be used to
  generate multilevel data for correlational or experimental designs,
  but not both at the same time, at least in the way I wanted. Maybe I’m
  wrong - {faux} is definitely worth a look. Also contains functions for
  converting continuous data to Likert with minimal distortion.
- [{fabricatr}](https://declaredesign.org/r/fabricatr/), part of the
  {declaredesign} packages : A very interesting set of packages that I
  have not fully gotten my head around, despite Dorothy Bishop’s
  encouragement that more people do so.
- [{wakefield}](https://github.com/trinker/wakefield) : A popular
  package for generating simulated data, {wakefield} is particularly
  useful for generating common demographic and psychological data
  columns, but also repeated measures and time series data. However,
  it’s not orientated towards multilevel structures, as far as I
  understand.

Adding mess, dirt, and data processing challenges:

- {wakefield} and {fabricatr} : As well as generating data, both
  packages also allow you to add problems.
- [{messy}](https://github.com/nrennie/messy) : A cool package for
  adding messiness to existing data. However, I wanted to make much,
  much more mess.
- [{toddler}](https://github.com/rbcavanaugh/toddler) : Very well named
  and adds even more mess than {messy}, but I wanted even more chaos.

## License

© Ian Hussey (2025-2026)

MIT license

## Suggested citation

Hussey, I. (2026) *truffle*: Messy data with known effects for teaching
data wrangling. <https://github.com/ianhussey/truffle>.
<doi:%5B10.5281/zenodo.21441764>\](<https://doi.org/10.5281/zenodo.21441764>)
