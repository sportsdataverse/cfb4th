## Release summary

This is the first CRAN submission of cfb4th (version 0.3.0), which estimates
the outcomes of fourth down plays in college football and compares the win
probability of going for it, attempting a field goal and punting. It is the
college-football counterpart of 'nfl4th' (CRAN) and scores plays with the
fourth-down decision surface of 'cfbfastR', exported there as
`cfbfastR::cfb_fourth_down_decisions()`. It needs 'cfbfastR' (>= 3.1.0),
accepted on CRAN on CFBFASTR_ACCEPTED_DATE.

## Test environments

All on commit 4872bab4 (2026-12-11). **Stale: `load_4th_pbp()` and
`add_4th_probs()` changed after it (2004-2013 seasons, 2026-12-14); re-run
these checks on the submitted commit before submitting.** 'cfbfastR' 3.1.0 was installed from its GitHub
main branch at 95345bb9, the commit submitted to CRAN.

* Local Windows 10 x64 (build 19045), R 4.6.0 (ucrt),
  `R CMD check --as-cran --timings --run-donttest` with the PDF manual, on
  the `R CMD build` tarball, with `_R_CHECK_CRAN_INCOMING_REMOTE_=true`, no
  API key and NOT_CRAN unset, 2026-12-11 (US Eastern): `Status: 1 NOTE`
  (New submission). Tests: 0 failures, 0 warnings, 5 skips, 72 passes.
  No example took over 1 s.
* R-hub v2, R-devel, `--as-cran --no-manual`
  (https://github.com/sportsdataverse/cfb4th/actions/runs/48930489645):
  `Status: OK` on linux and windows, tests 0 failures, 0 warnings, 5 skips,
  72 passes on each. Its macOS job hung in R setup for over an hour before
  the check started and was canceled.
* GitHub Actions R-CMD-check (`--as-cran --no-manual`, R release)
  (https://github.com/sportsdataverse/cfb4th/actions/runs/48930482062):
  macos-latest and ubuntu-latest passed.
* win-builder: not used (unreachable from this machine since 2026-11-24).

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Reverse dependencies

There are no reverse dependencies (this is a new package).

## Notes for the CRAN team

* cfb4th ships no models. 'cfbfastR' downloads the shared SportsDataverse
  fourth-down, field-goal and win-probability models and the punt
  distribution from a GitHub release (sportsdataverse-data,
  `cfb_model_artifacts`) on first use and caches them under
  `tools::R_user_dir("cfbfastR", "cache")`, or in `tempdir()` when
  `_R_CHECK_PACKAGE_NAME_` is set (under R CMD check); a cached copy older
  than a day is fetched again. A failed download leaves the decision
  columns `NA`, with a warning, rather than stopping.
  `cfb4th_clear_cache()` clears that cache (through
  `cfbfastR::cfb_clear_model_cache()`) and the folder cfb4th 0.2.0, never
  released on CRAN, cached its own models in; its example points the cache
  at a temporary folder first.
* 'xgboost' and 'arrow' are imported although cfb4th calls neither directly:
  'cfbfastR' scores the models with 'xgboost' and reads the punt distribution
  with 'arrow', but only suggests them, and without them no option (or no
  punt) can be scored.
* The `get_4th_plays()` example needs the network and is wrapped in
  `\donttest{}` and `try()`; it builds its one-game input inline and needs
  no API key. The `add_4th_probs()` and `make_table_data()` examples run
  only in an interactive session: under R CMD check they took 9.4 s and
  7.7 s elapsed (1.6 s and 1.0 s CPU), nearly all of it downloading the
  models.
* The `load_4th_pbp()` example runs only in an interactive session with a
  College Football Data API key set: it loads one whole season, the smallest
  call, and scores its ~10,000 fourth downs.
* The tests that need a model download skip on CRAN and run on the package's
  continuous integration on every push.
* There are no published references describing the methods in this package;
  it implements the decision framework of 'nfl4th' for college football.
