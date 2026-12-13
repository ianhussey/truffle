## Submission

This is a new submission.

## Test environments

- Ubuntu 24.04, R 4.3.3: `R CMD check --as-cran` Status OK (without the PDF
  manual and remote URL checks)
- GitHub Actions: macOS, Windows, and Ubuntu (R-devel, release, oldrel-1)
- local macOS (aarch64), R 4.5.2 (release): `devtools::check(remote = TRUE,
  manual = TRUE)`, 1 NOTE (New submission); `urlchecker::url_check()` clean
- win-builder (Windows), R-devel and R-release

## R CMD check results

0 errors | 0 warnings | 1 note.

The one NOTE is from the CRAN incoming feasibility check:

* "New submission".
* "Possibly misspelled words in DESCRIPTION: Cronbach's, Hussey, Likert". These
  are spelled correctly: Cronbach's alpha is a standard reliability statistic,
  Hussey is the author's surname (in the reference), and Likert is a standard
  type of rating scale.

## Notes for the reviewer

* The package generates synthetic teaching data. Functions call `set.seed()`
  only when the user passes a `seed` argument (default `NULL`). The one
  exception is `truffle_exercise()`, which without a seed draws one (so the
  exercise can be regenerated) and restores the random state afterwards.
  Examples write no files outside `tempdir()`. It has no compiled code.
* The package uses domain terms and author names that a spell-checker does not
  recognise but are spelled correctly and intentional (for example Likert,
  Cronbach, disattenuation, tidyselect). These are recorded in `inst/WORDLIST`
  so `spelling::spell_check_package()` passes with no spelling NOTE.
* All examples run (none are wrapped in `\dontrun{}` or `\donttest{}`); the
  slowest takes about one second. Examples and the vignette write only to
  `tempdir()` and delete what they write.
