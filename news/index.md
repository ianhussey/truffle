# Changelog

## truffle 0.9.16

- The Shiny app is now on the website, at
  <https://ianhussey.github.io/truffle/app/>. It runs entirely in the
  browser, so it needs neither R nor a server. The website workflow
  builds and publishes it. The links in the README, website and
  [`run_app()`](https://ianhussey.github.io/truffle/reference/run_app.md)
  help now point there.

## truffle 0.9.15

- New test-coverage workflow: coverage is reported in the job summary
  and, on main, as a README badge (written to a `badges` branch).

## truffle 0.9.14

- `cran-comments.md` records the local macOS
  `devtools::check(remote = TRUE, manual = TRUE)` and
  `urlchecker::url_check()` results, and notes
  [`run_app()`](https://ianhussey.github.io/truffle/reference/run_app.md).
- `inst/WORDLIST` adds “dataset’s”, so
  [`spelling::spell_check_package()`](https://docs.ropensci.org/spelling/reference/spell_check_package.html)
  is clean.
- `CITATION.cff` version matches DESCRIPTION.
- R-CMD-check CI no longer runs R-devel.

## truffle 0.9.13

- The Shiny app now ships with the package:
  [`run_app()`](https://ianhussey.github.io/truffle/reference/run_app.md)
  opens it, and
  [`list_apps()`](https://ianhussey.github.io/truffle/reference/run_app.md)
  lists the apps available. ‘shiny’ and ‘zip’ are suggested packages,
  and
  [`run_app()`](https://ianhussey.github.io/truffle/reference/run_app.md)
  asks to install them if they are missing. The app’s source moved from
  `shiny/` to `inst/apps/truffle/`. The online version is unchanged at
  <https://errors.shinyapps.io/truffle/>.

## truffle 0.9.12

- The documentation is reorganized into shorter articles. “Get started”
  ([`vignette("truffle")`](https://ianhussey.github.io/truffle/articles/truffle.md))
  makes and grades one exercise; the new
  [`vignette("class")`](https://ianhussey.github.io/truffle/articles/class.md)
  runs an exercise with a whole class (one version per student, what to
  hand out, keeping the seed private, grading everyone,
  reproducibility); the old introduction is split into
  [`vignette("generate")`](https://ianhussey.github.io/truffle/articles/generate.md)
  (data with known effects) and
  [`vignette("dirt")`](https://ianhussey.github.io/truffle/articles/dirt.md)
  (with a catalog of every kind of dirt, what it trains and which
  difficulty includes it). `vignette("exercises")` is now
  [`vignette("truffle")`](https://ianhussey.github.io/truffle/articles/truffle.md).
- New website article “Are the effects right?” simulates many datasets
  to show how closely observed effects match the targets: alpha is
  lowered by cutting responses into few response options, and observed
  Cohen’s d and correlations are attenuated by measurement error.

## truffle 0.9.11

- The documentation site is live at
  <https://ianhussey.github.io/truffle/>, and its address is in
  DESCRIPTION and the README.
- The Shiny app (`shiny/`, not part of the installed package) is rebuilt
  on
  [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md).
  It offers all four designs and three difficulties, an optional student
  id, and either a random study or one set by hand. It shows the brief,
  codebook and messy data, and gives two downloads: the student files
  and, separately, the instructor files. The old app put the clean data
  in the same download as the messy data, labeled millisecond completion
  times as seconds, and doubled the sample size of experiments.

## truffle 0.9.10

- `ggplot2` moved from Imports to Suggests: it is only used for the item
  histograms of
  [`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md),
  which returns `item_histograms = NULL` (with a message) when `ggplot2`
  is not installed.

## truffle 0.9.9

- New
  [`truffle_grade_class()`](https://ianhussey.github.io/truffle/reference/truffle_grade_class.md)
  grades a whole class at once: a folder of submissions (or a named list
  of data frames) against the versions from
  `truffle_exercise(student_ids = )`, or the `instructor` folder that it
  wrote. It returns one row per student with the shares of correct rows,
  columns, cells and results, a score from 0 to 100, and a note for
  missing, duplicated or unreadable submissions. Each student’s full
  report is kept in its `"grades"` attribute.

## truffle 0.9.8

- Exercises keep what students get apart from what the instructor keeps.
  `truffle_exercise(dir = )` writes two folders: `student/` (`data.csv`,
  `brief.md`, `codebook.csv`) to hand out, and `instructor/`
  (`solution.csv`, `key.rds` and the whole exercise as `exercise.rds`).
  With `student_ids`, each has one subfolder per student
  (`student/anna/`, `instructor/anna/`), so the whole `student/` folder
  can be handed out.
- `ex$dirty` is now plain data without attributes; before, its
  attributes held the answer key and the record of the dirt (careless
  responders, duplicates, test rows). The record is in `ex$log`, and
  `dirt_log(ex)` returns it.
- The brief no longer gives the seed, which would let students
  regenerate the solution. With `student_ids` it names the student
  instead.

## truffle 0.9.7

- [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
  without a `seed` no longer changes the caller’s random state: it draws
  a seed to store with the exercise and restores the random state
  afterwards.
- Fewer dependencies: `purrr` and `stringr` are no longer imported (base
  R does the same job in
  [`snuffle_sum_scores()`](https://ianhussey.github.io/truffle/reference/snuffle_sum_scores.md)).
- CRAN hygiene: every example runs in under a second and the tests in
  under 20 seconds; `cran-comments.md` describes the handling of seeds.

## truffle 0.9.6

- The README starts with a five-minute path for instructors: make an
  exercise, hand it out, choose the design and difficulty, give each
  student their own version, and grade it. It then summarizes what is in
  the package and the argument conventions.
- A pkgdown site (`_pkgdown.yml`) with the reference grouped by task
  (exercises, generators, answer keys, dirt for values, structure and
  files, helpers for students), built and deployed by a new GitHub
  Actions workflow.

## truffle 0.9.5

- [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
  gains a first argument, `design`, with exercises for every study
  design: `"between"` (the default, unchanged), `"crosssectional"`
  (questionnaires without conditions; the task ends in correlations),
  `"prepost"` (a randomized pre-post design; the task ends in comparing
  the change) and `"rt"` (a reaction-time experiment with one row per
  trial). Each has its own brief and codebook.
- [`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
  applies reaction-time dirt to data from
  [`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md):
  impossible reaction times and missing-value codes, duplicated trials,
  reaction times as text with units or in seconds, accuracy coded as
  words, inconsistent condition labels and a pilot participant.
- [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
  matches trial-level data by `id` and `trial`, compares the
  reaction-time effect for reaction-time data, and the correlations
  between scales for cross-sectional data. Its report starts with “Rows”
  instead of “Participants”.

## truffle 0.9.4

- API freeze before the first release. Arguments now follow the same
  conventions in every function, documented in
  [`?truffle`](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  (“Argument conventions”):
  - `seed` is always the last argument (before `...`). It moved in
    [`dirt_colnames()`](https://ianhussey.github.io/truffle/reference/dirt_colnames.md),
    [`dirt_dates()`](https://ianhussey.github.io/truffle/reference/dirt_dates.md),
    [`dirt_missingness()`](https://ianhussey.github.io/truffle/reference/dirt_missingness.md),
    [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
    and
    [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md);
    calls that name `seed` are unaffected.
  - [`dirt_missingness()`](https://ianhussey.github.io/truffle/reference/dirt_missingness.md)
    takes `cols` before `col_pattern`, like the other `dirt_` functions.
  - [`truffle_demographics()`](https://ianhussey.github.io/truffle/reference/truffle_demographics.md)
    gains a `seed` argument.
  - Every `seed` is documented the same way: it is passed to
    [`set.seed()`](https://rdrr.io/r/base/Random.html), so it changes
    the global random state, and `NULL` leaves it alone. This stays as
    it is, so a pipeline is reproducible after one
    [`set.seed()`](https://rdrr.io/r/base/Random.html).
- [`truffle_sum_scores_by_scale()`](https://ianhussey.github.io/truffle/reference/truffle_sum_scores_by_scale.md)
  gains `cols`, and uses the answer key when there is one: custom item
  names are scored, reverse-keyed items are reversed, and pre-post data
  get one sum score per time point. Scales named `X1`, `X2`, …, `X10`
  are ordered numerically.
- `truffle_likert(return_continuous = TRUE)` is kept, for instructors
  who want the latent and continuous data.

## truffle 0.9.3

- The answer key records the versions of R, truffle and lavaan that
  generated the data (`versions`). A new “Reproducibility” section in
  [`?truffle_key`](https://ianhussey.github.io/truffle/reference/truffle_key.md),
  the README and the exercises vignette explain that a seed reproduces
  the same data only with the same truffle and lavaan versions.

## truffle 0.9.2

- [`dirt_colnames()`](https://ianhussey.github.io/truffle/reference/dirt_colnames.md)
  no longer adds the unit ” (ms)” to column names, which produced
  nonsense such as “Age (ms)”; it adds ” (1)“, as when a file is saved
  twice, instead.

## truffle 0.9.1

- The exercises vignette no longer contains a worked solution, so
  students (and AI tools) can’t find and reuse one; it now shows a
  grading report for an uncleaned attempt instead. The package contains
  no worked solutions.

## truffle 0.9.0

- New
  [`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
  generates pre-post designs (one condition) and mixed designs (two or
  more conditions, e.g. a 2 x 2 RCT) in wide format, with a test-retest
  correlation and a condition-by-time interaction, and an answer key
  with change-score results.
- New
  [`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)
  generates trial-level reaction time data for a within-participant
  task, with participant differences in speed and effect size, errors,
  anticipations and lapses. The answer key gives the results for three
  exclusion pipelines.
- [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  gains `response_shift`, for floor and ceiling effects and skewed
  responses. It uses no random numbers, so seeds give the same draws as
  before.
- [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
  handles pre-post data;
  [`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md)
  says to use the answer key for pre-post and reaction time data.

## truffle 0.8.0

- Exercises and grading:
  - New
    [`dirt_preset()`](https://ianhussey.github.io/truffle/reference/dirt_preset.md)
    applies a sensible chain of dirt at one of three difficulties
    (`"easy"`, `"medium"`, `"hard"`) and keeps the ideally cleaned data
    in its `"solution"` attribute.
  - New
    [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md)
    makes a whole exercise in one call: dirty data, a brief, a codebook,
    the solution and the answer key. It can write the student’s files to
    a folder, randomizes the study and the dirt, and makes one version
    per student with `student_ids`.
  - New
    [`truffle_grade()`](https://ianhussey.github.io/truffle/reference/truffle_grade.md)
    compares a cleaned dataset with the solution: missing, extra and
    duplicated participants, missing and extra columns, wrong cell
    values, and the main results.
- New vignette “Exercises, solutions and grading” with a worked
  solution.

## truffle 0.7.0

- Different dirt in every dataset, so a cleaning script written once
  does not solve the next exercise:
  - [`dirt_demographics()`](https://ianhussey.github.io/truffle/reference/dirt_demographics.md)
    gains `gender_coding` (words, letters, numbers, German, or
    `"random"`) and `typos = "generated"` (new misspellings by random
    edits instead of a fixed list);
  - `dirt_missingness(pool = "random")` draws 2 to 4 missing codes per
    dataset from a larger pool;
  - [`dirt_dates()`](https://ianhussey.github.io/truffle/reference/dirt_dates.md)
    gains `n_formats`, to use a random subset of formats;
  - [`dirt_untidy()`](https://ianhussey.github.io/truffle/reference/dirt_untidy.md)
    gains `pattern`, including `"random"`, for the block/trial format;
  - [`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md)
    gains `headers = "random"` and `seed`;
  - `dirt_impossible_values(replacement_value = "random")` draws 2 or 3
    kinds of impossible value per dataset. The choices are recorded in
    attributes.
- New
  [`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)
  collects the records left by `dirt_` functions (name maps, duplicates,
  true dates, careless rows, checks, codings, and so on) into one list.

## truffle 0.6.0

- New dirt types:
  - [`dirt_categories()`](https://ianhussey.github.io/truffle/reference/dirt_categories.md):
    inconsistent labels in categorical columns (spaces, case,
    abbreviations, typos, synonyms);
  - [`dirt_value_labels()`](https://ianhussey.github.io/truffle/reference/dirt_value_labels.md):
    Likert responses as text labels, with optional inconsistent wording;
  - [`dirt_long()`](https://ianhussey.github.io/truffle/reference/dirt_long.md):
    item responses in long format;
  - [`dirt_split()`](https://ianhussey.github.io/truffle/reference/dirt_split.md):
    two tables to join, with differently formatted ids and participants
    missing from one table;
  - [`dirt_free_text()`](https://ianhussey.github.io/truffle/reference/dirt_free_text.md):
    a comments column with commas, quotes, line breaks and accented
    characters;
  - [`dirt_pii()`](https://ianhussey.github.io/truffle/reference/dirt_pii.md):
    fictional names, email addresses, IP addresses and phone numbers to
    remove;
  - [`dirt_survey_export()`](https://ianhussey.github.io/truffle/reference/dirt_survey_export.md):
    survey-platform export format, with metadata columns, preview rows,
    unfinished responses and extra header rows.
- [`dirt_untidy()`](https://ianhussey.github.io/truffle/reference/dirt_untidy.md)
  and the new functions keep the answer key attribute when reordering
  columns.

## truffle 0.5.0

- Dirt that changes the answer:
  - new
    [`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md)
    replaces some participants’ responses with straight-lining,
    midpoint, alternating or random patterns, optionally shortening
    their completion times, and logs them in the `"careless"` attribute;
  - new
    [`dirt_checks()`](https://ianhussey.github.io/truffle/reference/dirt_checks.md)
    adds attention-check items (placed among the items) and a
    manipulation check, which careless participants mostly fail. The
    instructed values and who failed are in the `"checks"` attribute;
  - new
    [`dirt_test_rows()`](https://ianhussey.github.io/truffle/reference/dirt_test_rows.md)
    adds researcher test rows (ids like 0 or 999, uniform responses,
    very short completion times, dates before data collection);
  - [`dirt_impossible_values()`](https://ianhussey.github.io/truffle/reference/dirt_impossible_values.md)
    and
    [`dirt_duplicates()`](https://ianhussey.github.io/truffle/reference/dirt_duplicates.md)
    gain `by_condition`, to concentrate the dirt in some conditions (as
    does
    [`dirt_careless()`](https://ianhussey.github.io/truffle/reference/dirt_careless.md)).

## truffle 0.4.0

- More study designs in
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md):
  - unequal group sizes: `n_per_condition` can give one size per
    condition;
  - more than two conditions: `condition_names` can name any number. The
    new `study_design = "factorial_between"` is a synonym of
    `"factorial_between2"`. By default every condition differs from the
    first by `approx_d_between_groups`; the new `latent_means` sets each
    condition’s latent mean (a vector, or a scale-by-condition matrix);
  - `p_null` gives each scale a chance of having no effect;
  - `scales` uses presets modeled on common questionnaires, listed by
    the new
    [`truffle_scale_presets()`](https://ianhussey.github.io/truffle/reference/truffle_scale_presets.md)
    (PHQ-9, GAD-7, BDI-II, Rosenberg self-esteem, PSS-10, SWLS, BFI
    extraversion): item counts, response options, typical alpha and
    reverse-keyed item positions, with item columns named after the
    scale. `n_items` is no longer required when `scales` is given.
- The answer key gains `latent_means` and, with more than two
  conditions, reports a one-way ANOVA (F, df1, df2, p, eta squared) per
  scale.
- [`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md)
  accepts more than two conditions and then returns `eta_sq` instead of
  `cohens_d`.
- [`truffle_demographics()`](https://ianhussey.github.io/truffle/reference/truffle_demographics.md)
  gains `age_r`, to make age correlate with chosen scales’ sum scores.
  The targets and observed correlations are added to the answer key as
  `covariates`.
- Existing calls give the same data for the same seed.

## truffle 0.3.0

- Answer keys. Every dataset from
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  now carries an answer key in the `"truffle_key"` attribute, returned
  by the new
  [`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md).
  It holds the generating parameters (`targets`, `target_r`), the
  item-to-scale map (`items`), and the results for the sample: N, M and
  SD per condition, Cohen’s d with a 95% CI, Student’s t-test and
  Cronbach’s alpha (`results`) and the sum-score correlations (`r`).
- [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  gains `reverse_items`, to reverse-key a number of randomly chosen
  items per scale or named items.
- [`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md):
  - uses the answer key when present, so custom item prefixes and
    reverse-keyed items are handled; otherwise scales are found with the
    new `id_regex` argument;
  - works for cross-sectional data (no `condition` column), returning
    `cohens_d = NULL`;
  - also returns Cronbach’s alpha per scale (`alpha`);
  - computes d as the second condition minus the first in the order used
    when generating (previously alphabetical, which flipped the sign for
    some custom `condition_names`), and on complete cases rather than
    prorated sums.
- The documentation of
  [`snuffle_sum_scores()`](https://ianhussey.github.io/truffle/reference/snuffle_sum_scores.md)
  and
  [`truffle_sum_scores_by_scale()`](https://ianhussey.github.io/truffle/reference/truffle_sum_scores_by_scale.md)
  now explains when to use each.
- New simulation tests check that generated data recover the target
  alpha, d and r.

## truffle 0.2.0

- More realistic dirt. New options are off by default, so existing code
  gives the same data for the same seed unless noted.
  - [`dirt_demographics()`](https://ianhussey.github.io/truffle/reference/dirt_demographics.md)
    now dirties existing `age` and `gender` columns in place instead of
    overwriting them with new random values, so the clean values are
    known. It can add age typos (`p_age_typo`) and birth years typed
    instead of ages (`p_birth_year`), gains `seed`, and works without an
    `id` column. Spelled-out ages now match the true age.
  - [`dirt_duplicates()`](https://ianhussey.github.io/truffle/reference/dirt_duplicates.md)
    can add near-duplicates (`prop_near`) and partial duplicates
    (`prop_partial`), gains `seed`, and records added rows in the
    `"duplicates"` attribute.
  - [`dirt_untidy()`](https://ianhussey.github.io/truffle/reference/dirt_untidy.md)
    can merge existing columns (`cols`, `sep`, `remove`), e.g. `age` and
    `gender` into `"24/female"`, and gains `seed`.
  - [`dirt_dates()`](https://ianhussey.github.io/truffle/reference/dirt_dates.md)
    can add dates outside the data-collection window (`p_outside`),
    ambiguous day/month dates (`p_ambiguous`) and date-times near
    midnight with UTC offsets (`p_tz_shift`), and records the intended
    dates in the `"true_dates"` attribute.
  - [`dirt_numbers()`](https://ianhussey.github.io/truffle/reference/dirt_numbers.md)
    can mix formats and units within a column (`p_mixed`), and add
    approximate values (`p_approx`) and ranges (`p_range`). `NA` now
    stays `NA` instead of becoming `"NA ms"`.
  - [`dirt_missingness()`](https://ianhussey.github.io/truffle/reference/dirt_missingness.md)
    gains `cols`, MAR and MNAR mechanisms (`mechanism`, `mar_col`,
    `strength`) and per-column missing codes (`pool` as a named list).
    Fixed: `col_pattern` was ignored when `dirtier = FALSE` and was
    treated as a literal prefix rather than a regular expression when
    `dirtier = TRUE`.
  - [`dirt_impossible_values()`](https://ianhussey.github.io/truffle/reference/dirt_impossible_values.md)
    gains `cols`, `col_pattern`, `seed`, a pool of replacement values,
    and `n_levels` to derive plausible out-of-range values per column.
  - [`dirt_colnames()`](https://ianhussey.github.io/truffle/reference/dirt_colnames.md)
    gains `style = "platform"` (`Q3_1`-style names) and
    `style = "question"` (full question text), with `keep` and `labels`.
  - New
    [`write_dirty()`](https://ianhussey.github.io/truffle/reference/write_dirty.md)
    writes a data frame, or the output of
    [`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md),
    with notes above and below the data, other delimiters and decimal
    marks, Latin-1 encoding, a byte order mark or Windows line endings.

## truffle 0.1.8

- Prepared for CRAN review, following the CRAN policies and the review
  of psychdsish:
  - Examples now run: removed `\dontrun{}` from all examples, and fixed
    the examples for
    [`dirt_dates()`](https://ianhussey.github.io/truffle/reference/dirt_dates.md),
    [`dirt_impossible_values()`](https://ianhussey.github.io/truffle/reference/dirt_impossible_values.md)
    and
    [`truffle_check()`](https://ianhussey.github.io/truffle/reference/truffle_check.md),
    which called a missing function, used a wrong argument name, or used
    an undefined object. Added examples for
    [`dirt_numbers()`](https://ianhussey.github.io/truffle/reference/dirt_numbers.md),
    [`truffle_reaction_times()`](https://ianhussey.github.io/truffle/reference/truffle_reaction_times.md)
    and
    [`truffle_sum_scores_by_scale()`](https://ianhussey.github.io/truffle/reference/truffle_sum_scores_by_scale.md).
  - [`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md)
    now deletes its temporary file, and its example and the vignette
    write only to [`tempdir()`](https://rdrr.io/r/base/tempfile.html)
    and clean up afterwards.
  - Shortened the Title to under 65 characters, put package names in
    single quotes in the Description, and cited the Zenodo DOI there.
  - Added the GitHub repository to `URL` and the `cph` role.
  - Excluded `CITATION.cff` and an unused logo from the build, shrank
    the logo, and dropped the unused `kableExtra` suggestion.
- Fixed documentation that did not match the code: the defaults of
  `meanlog` and `sdlog` in
  [`truffle_reaction_times()`](https://ianhussey.github.io/truffle/reference/truffle_reaction_times.md),
  the return value of
  [`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md)
  (a character vector), and argument names in the return values of
  [`dirt_impossible_values()`](https://ianhussey.github.io/truffle/reference/dirt_impossible_values.md)
  and
  [`dirt_untidy()`](https://ianhussey.github.io/truffle/reference/dirt_untidy.md).

## truffle 0.1.7

- [`round_p_value()`](https://ianhussey.github.io/truffle/reference/round_p_value.md)
  now rounds half up (e.g., `.0445` → `.045`), with a small tolerance so
  floating-point representation error does not change the result
  (`0.1235` → `.124`). Previously
  [`formatC()`](https://rdrr.io/r/base/formatc.html) rounded the stored
  binary value.
- [`round_p_value()`](https://ianhussey.github.io/truffle/reference/round_p_value.md)
  gains an `alpha` argument (default `.05`). When rounding would move a
  value across `alpha` (e.g., `.0499` → `.050`), extra decimal places
  are shown instead (`.0499`). Use `alpha = NULL` to disable.
- [`round_p_value()`](https://ianhussey.github.io/truffle/reference/round_p_value.md)
  now reports values that round to 1 as `> .999` (as `papaja::apa_p()`
  does) rather than `1.000`, and errors on values outside \[0, 1\]
  instead of silently capping them.

## truffle 0.1.6

- Prepared the package for CRAN: moved runtime dependencies from
  `Depends` to `Imports`, namespaced all external function calls, and
  added `URL`, `BugReports`, `Language`, and testthat configuration to
  `DESCRIPTION`.
- Added a `testthat` (edition 3) test suite covering the `truffle_`,
  `dirt_`, and `snuffle_` functions, plus a spelling check and
  `inst/WORDLIST`.
- Added a GitHub Actions `R-CMD-check` workflow across macOS, Windows,
  and Linux (R-devel, release, oldrel-1).
- Converted the vignette from Quarto to a knitr/rmarkdown vignette so it
  builds on CRAN.
- Fixed the `LICENSE` file to the CRAN two-line format and added
  `LICENSE.md`.
- Removed an unfinished, duplicated three-group definition of
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
  that shadowed the working two-group/cross-sectional version.

## truffle 0.1.0

- Initial version: `truffle_*` functions to generate item-level Likert
  data with known effects, `dirt_*` functions to add realistic
  data-processing challenges, and helpers to check and score the
  generated data.
