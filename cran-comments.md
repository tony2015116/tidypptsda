## Resubmission

This is a resubmission of a new package. In response to the review of
1.6.4 (Leonore Hochhauser) I have:

* Rewritten the Description so that it does not start with "Tools to", and
  removed the single quotes around NEDAP and FIRE (they are makers of
  feeding stations, not software).
* Removed the default path of `write_results()`: the folder `dir` must now
  be given. Examples, tests and vignettes only write to `tempdir()`
  (vignette chunks that write to other folders have `eval = FALSE`).
* Reset `options(width)` at the end of the vignettes that change it.
* Called `on.exit()` immediately after `options()` in `run_pipeline()`.
* Also: the validation functions that take a `seed` now restore the user's
  random number state on exit.

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.
* Possibly misspelled words in DESCRIPTION (Jiao, et al.): "Jiao" is an
  author name and "et al." is part of the references
  (Casey et al. 2005, Jiao et al. 2014).

## Test environments

* local: Windows 11, R 4.6.1
* Linux (Ubuntu), R 4.3.3, with `--as-cran`
* win-builder: R-devel

## Notes

* Examples of `validate_outliers()`, `validate_truncation()` and
  `write_report()` run longer and are wrapped in `\donttest{}`; with
  `--run-donttest` each takes less than 5 s.
