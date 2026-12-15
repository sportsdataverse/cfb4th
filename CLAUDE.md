# CLAUDE.md — cfb4th Development Guide

`cfb4th` estimates outcomes of NCAA-football fourth-down plays and
computes the optimal decision (go / field goal / punt) — the CFB
analogue of [`nfl4th`](https://www.nfl4th.com). It consumes `cfbfastR`
play-by-play and the shared SportsDataverse CFB models through
cfbfastR’s fourth-down surface. Distributed via r-universe
(`sportsdataverse.r-universe.dev`); CRAN install is commented out in
`README.Rmd`.

- **Version**: 0.3.0 (per `DESCRIPTION`) — **License**: MIT — **R**: \>=
  4.1.0
- **Repo**: <https://github.com/sportsdataverse/cfb4th> —
  **Maintainer**: Saiem Gilani
- **Branch**: `main` is the default and release branch.

## Commands

R-package workflow (roxygen2 / devtools), verified against `tests/`,
`NAMESPACE`, and `.github/workflows/` (`R-CMD-check.yaml`,
`pkgdown.yaml`):

``` r

devtools::load_all()                 # interactive dev
devtools::document()                 # regenerate man/ + NAMESPACE after roxygen edits
devtools::test()                     # testthat (edition 3); tests/testthat/test-basic.R
devtools::check()                    # full R CMD check — run before a PR
devtools::build_readme()             # re-render README.md from README.Rmd (never hand-edit README.md)
pkgdown::build_site()                # build docs site locally
```

## Architecture

Public surface is **5 exported functions** (`NAMESPACE`), all driven by
[`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md):

| Function | File | Role |
|----|----|----|
| `add_4th_probs(df)` | `R/wrappers.R` | **Main entry.** Adds go/FG/punt win-prob columns to a 4th-down frame (raw `cfbfastR` pbp or a hand-built one-play tibble). |
| `get_4th_plays(df)` | `R/get_game_data.R` | Pulls/builds the per-play game-state frame consumable by [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md). |
| `load_4th_pbp(seasons)` | `R/wrappers.R` | Season loader: [`cfbfastR::load_cfb_pbp()`](https://cfbfastR.sportsdataverse.org/reference/load_cfb_pbp.html) (2014+) or [`cfbfastR::load_espn_cfb_pbp()`](https://cfbfastR.sportsdataverse.org/reference/load_espn_cfb_pbp.html) mapped by `espn_to_cfbfastr()` (2004-2013) + `cfbd_betting_lines()` spread/OU join → [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md). **Seasons must be \>= 2004** (errors otherwise). |
| `make_table_data(df)` | `R/table_functions.R` | Formats one [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md) play into `gt`-ready table data. |
| `cfb4th_clear_cache(type)` | `R/cache.R` | Clears cfbfastR’s model cache and the folder cfb4th 0.2.0 cached its models in. |

**Pipeline** (`add_4th_probs` in `R/wrappers.R`):
`prepare_cfbfastr_data()` (when `type` is absent, filters `down == 4`
and the scorable plays) → `prepare_df()` (`R/helpers.R`: fills a missing
`season`, sets `down = 4`, resets negative timeouts) →
`score_fourth_downs()` (`R/decision_functions.R`), which hands each
season’s plays to `cfbfastr_fourth_down()` →
[`cfbfastR::cfb_fourth_down_decisions()`](https://cfbfastR.sportsdataverse.org/reference/cfb_fourth_down_decisions.html).
cfb4th has no scoring engine of its own since 0.3.0: the go / FG / punt
state transitions, EP / WP scoring and kneel-out clamps are cfbfastR’s.

## Models (cfbfastR’s shared models — the key gotcha)

Nothing loads at package load (`R/zzz.R` is a comment). The models are
the shared SportsDataverse CFB models in the `cfb_model_artifacts`
release of sportsdataverse-data (`fd_model.ubj`, `wp_spread.ubj`,
`ep_model.ubj`, `fg_model.ubj`, `punt_distribution.parquet`, listed in
its `MANIFEST.json`), the same ones cfbfastR and sportsdataverse-py
score. cfbfastR (\>= 3.1.0) downloads and caches them
(`tools::R_user_dir("cfbfastR", "cache")`, a day’s TTL;
[`tempdir()`](https://rdrr.io/r/base/tempfile.html) under R CMD check).
A refit published there reaches cfb4th with no cfb4th change, but the
TTL only governs the disk copy: a session that has already loaded a
model keeps it until
[`cfb4th_clear_cache()`](https://cfb4th.sportsdataverse.org/reference/cfb4th_clear_cache.md)
(or
[`cfbfastR::cfb_clear_model_cache()`](https://cfbfastR.sportsdataverse.org/reference/cfb_clear_model_cache.html))
drops it or R restarts, and a new session reads the disk copy until it
is a day old.

- [`cfbfastR::cfb_fourth_down_decisions()`](https://cfbfastR.sportsdataverse.org/reference/cfb_fourth_down_decisions.html)
  (exported in cfbfastR 3.1.0) is a thin wrapper over cfbfastR’s
  internal `.pbp_add_fourth_down()`. Never call the internal with `:::`
  from `R/`: CRAN policy forbids it even with the same Maintainer. Tests
  may call cfbfastR internals (`.wp_pos_team_spread()`) only under
  `skip_on_cran()`. `tests/testthat/test-parity-cfbfastr.R` pins the
  contract on 302 real 2023 plays (exact match).
- `fd_model` and `fg_model` take a one-hot rule era from `season` (cuts
  2006 / 2013 / 2020); cfbfastR takes the season as a scalar, so plays
  are scored season by season. A missing `season` warns and scores the
  current year.
- `spread` is the CFBD home line (negative = home favored); cfbfastR
  turns it into the possession team’s spread (positive = favored) and
  implied total.
- cfbfastR returns `fourth_down_fg_make_prob`; cfb4th renames it
  `fg_make_prob`.
- `xgboost` and `arrow` are Imports (via `importFrom`) though cfb4th
  calls neither: cfbfastR only Suggests them, and without `arrow`
  `punt_wp` is `NA`.
- cfbfastR never raises from the surface; cfb4th warns when no play
  comes back scored (usually a failed download, which cfbfastR remembers
  for the session).
- [`cfb4th_clear_cache()`](https://cfb4th.sportsdataverse.org/reference/cfb4th_clear_cache.md)
  calls
  [`cfbfastR::cfb_clear_model_cache()`](https://cfbfastR.sportsdataverse.org/reference/cfb_clear_model_cache.html)
  and removes the 0.2.0-era `tools::R_user_dir("cfb4th", "cache")`; its
  `type` is deprecated.

`R/sysdata.rda` holds only `team_info` (see `data-raw/sysdata.R`).
`data-raw/_fg_mod.R`, `_go_for_it_cfb_mod.R`, `_punt_mod.R` fit the
retired 0.1-0.2 models (kept for the record).

## Conventions

- **Tidy-eval / data-masking**: use `.data$col` and quoted column names
  in dplyr/tidyr to avoid R CMD check NOTEs (NEWS 0.1.2 was a
  tidy-select cleanup pass).
- **Style**: `styler::tidyverse_style()` (per file headers).
  `import(dplyr)`; `%>%` re-exported from magrittr;
  `importFrom(xgboost, xgb.load)`, `importFrom(arrow, read_parquet)`.
- Never hand-edit `NAMESPACE` or `man/*.Rd` — regenerate with
  `devtools::document()`.
- `_pkgdown.yml` is the docs config (bootstrap 5, plausible analytics);
  reference groups list the 5 exports.

## Gotchas

- **The models need network on first use** (then cfbfastR’s cache serves
  them). The tests that score plays `skip_on_cran()` and
  `skip_if_offline()`; the examples are `\donttest{try()}`.
- **cfbfastR \>= 3.1.0 is not on CRAN yet** (CRAN has 3.0.0). CI
  installs it from GitHub through `Config/Needs/check` /
  `Config/Needs/coverage`; a CRAN submission of cfb4th has to wait for
  cfbfastR 3.1.0 on CRAN.
- **`load_4th_pbp(seasons)` rejects seasons \< 2004** (the shared models
  and the published pbp start there). 2004-2013 come from
  [`cfbfastR::load_espn_cfb_pbp()`](https://cfbfastR.sportsdataverse.org/reference/load_espn_cfb_pbp.html),
  renamed by `espn_to_cfbfastr()`; CFBD has no lines before 2013, so
  those games use ESPN’s line, and a game without one (all of 2004) is
  not scored: ESPN’s no-line placeholder spread (2.5) is never taken as
  a line. A game with a spread but no total is scored on sdv-py’s
  placeholder total (55.5), as sdv-py scores it, because
  `overUnderAvailable` is published NA (66 of 608 2010 games with a
  spread, 28 of 848 in 2013). CFBD is not called before 2013. A season
  file without the availability flags reads them as NA (no spread flag:
  not scored).
- **[`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  joins scores back on a private `.cfb4th_row` key**, so a caller’s own
  `index` column (from
  [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md))
  survives.
- **Betting lines drive WP inputs**:
  [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  pulls `cfbd_betting_lines()`, factor-ranks providers (`consensus`,
  `teamrankings`, …), and slices one spread/OU per `game_id` — spread/OU
  are model inputs, not passthroughs.

## Reference

pkgdown site: <https://cfb4th.sportsdataverse.org/>. Update `NEWS.md`
under the current version heading for user-facing changes.

## Commit Convention

[Conventional Commits](https://www.conventionalcommits.org/) — e.g.
`fix: correct go-for-it WP near own goal line`,
`docs: refresh README models note`. Use `type!:` or a `BREAKING CHANGE:`
footer for breaking changes.

**Never add AI tools (Claude, Copilot, etc.) as commit co-authors.**

## Cheat sheet

There is a printable two-page reference for this package at
<https://sportsdataverse.org/cheatsheets/sdvplotR-cfb4th-cfbseedR.pdf>,
one of [a set covering every SportsDataverse
package](https://sportsdataverse.org/cheatsheets). Keep it in mind when
adding or renaming an exported function: the sheet is a hand-built
canvas, so a surface change means the sheet needs a revision too.
