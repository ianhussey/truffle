# truffle: Create Teaching Datasets with Known Effects Hidden in Messy Data

Generate datasets with known statistical effects (truffles) that
students must rediscover, then bury them in realistic data-processing
challenges (dirt) that must be cleaned first. See
[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md)
for the main data generator. The vignettes cover exercises and grading
([`vignette("truffle", package = "truffle")`](https://ianhussey.github.io/truffle/articles/truffle.md)),
running an exercise with a class
([`vignette("class", package = "truffle")`](https://ianhussey.github.io/truffle/articles/class.md)),
generating data
([`vignette("generate", package = "truffle")`](https://ianhussey.github.io/truffle/articles/generate.md))
and adding dirt
([`vignette("dirt", package = "truffle")`](https://ianhussey.github.io/truffle/articles/dirt.md)).

## Argument conventions

The same argument names mean the same thing in every function:

- `prop`: the share of rows, cells or names that a `dirt_` function
  changes (between 0 and 1).

- `p_*` (e.g., `p_na`, `p_fail`): the probability of one particular kind
  of problem, per row or per value.

- `cols` and `col_pattern`: the columns to work on, given as names
  (`cols`) or as a regular expression (`col_pattern`). If both are
  given, `col_pattern` is ignored. Functions that work on one column use
  `col`.

- `seed`: always the last argument (before `...`). A seed is passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html), so like
  [`set.seed()`](https://rdrr.io/r/base/Random.html) it changes the
  global random state, and a pipeline of `dirt_` functions with no seeds
  of their own is reproducible after one call to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). The default `NULL`
  leaves the random state alone.

- `n_per_condition` (for
  [`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md),
  [`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
  and
  [`truffle_exercise()`](https://ianhussey.github.io/truffle/reference/truffle_exercise.md))
  and `n_participants` (for
  [`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)):
  the sample size.

[`truffle_likert()`](https://ianhussey.github.io/truffle/reference/truffle_likert.md),
[`truffle_prepost()`](https://ianhussey.github.io/truffle/reference/truffle_prepost.md)
and
[`truffle_rt_trials()`](https://ianhussey.github.io/truffle/reference/truffle_rt_trials.md)
attach an answer key (see
[`truffle_key()`](https://ianhussey.github.io/truffle/reference/truffle_key.md)),
and the `dirt_` functions record what they changed (see
[`dirt_log()`](https://ianhussey.github.io/truffle/reference/dirt_log.md)).

## See also

Useful links:

- <https://ianhussey.github.io/truffle/>

- <https://github.com/ianhussey/truffle>

- [doi:10.5281/zenodo.21441764](https://doi.org/10.5281/zenodo.21441764)

- Report bugs at <https://github.com/ianhussey/truffle/issues>

## Author

**Maintainer**: Ian Hussey <ian.hussey@unibe.ch>
([ORCID](https://orcid.org/0000-0001-8906-7559)) \[copyright holder\]
