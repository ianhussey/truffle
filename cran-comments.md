## Submission

This is a new submission.

## Test environments

- local macOS (aarch64), R 4.5.2 (release)
- Ubuntu 24.04, R 4.3.3: `R CMD check --as-cran` Status OK (without the PDF
  manual and remote URL checks)
- GitHub Actions: macOS, Windows, and Ubuntu (R-devel, release, oldrel-1)
- win-builder (x86_64-w64-mingw32), R-devel, via `devtools::check_win_devel()`

## R CMD check results

0 errors | 0 warnings | 1 note.

The one NOTE is the standard "New submission" flag.

## Notes for the reviewer

* The package generates synthetic teaching data. Functions call `set.seed()`
  only when the user passes a `seed` argument (default `NULL`), and write no
  files outside `tempdir()`. It has no compiled code.
* The package uses domain terms and author names that a spell-checker does not
  recognise but are spelled correctly and intentional (for example Likert,
  Cronbach, disattenuation, tidyselect). These are recorded in `inst/WORDLIST`
  so `spelling::spell_check_package()` passes with no spelling NOTE.
* All examples run (none are wrapped in `\dontrun{}` or `\donttest{}`); the
  slowest takes about one second. Examples and the vignette write only to
  `tempdir()` and delete what they write.
