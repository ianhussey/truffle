## Submission

This is a new submission.

## Test environments

- local macOS Tahoe 26.6 (aarch64), R 4.5.2: `devtools::check(remote = TRUE,
  manual = TRUE)`, 0 errors, 0 warnings, 1 NOTE (New submission);
  `urlchecker::url_check()` clean (2026-12-14, truffle 0.9.13)
- GitHub Actions: macOS and Windows (release), Ubuntu (release, oldrel-1)
- win-builder (Windows), R-devel and R-release: to be run on the final
  version before submission

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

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
* `run_app()` starts a bundled 'Shiny' app (in `inst/apps/`), so its example
  runs only in interactive sessions; 'shiny' is in Suggests and the rest of
  the package works without it.
