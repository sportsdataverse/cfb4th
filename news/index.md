# Changelog

## cfb4th 0.3.0

- First CRAN release.
- **The fourth-down decision now uses the shared SportsDataverse
  models.**
  [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  (and so
  [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md))
  scores each option with the fourth-down surface of ‘cfbfastR’ (\>=
  3.1.0),
  [`cfbfastR::cfb_fourth_down_decisions()`](https://cfbfastR.sportsdataverse.org/reference/cfb_fourth_down_decisions.html):
  the fourth-down yards-gained model (`fd_model`, nine features
  including the rule era), the expected-points, spread-aware
  win-probability and field-goal models and the punt end-yardline
  distribution of the `cfb_model_artifacts` release of
  sportsdataverse-data – the models ‘cfbfastR’ and sportsdataverse-py
  score. A play gets the same `go_wp`, `fg_wp`, `punt_wp` and `go_boost`
  here as in ‘cfbfastR’ play-by-play; a parity test on 302 real 2023
  fourth downs pins that. The numbers change from 0.2.0, whose own
  2014-2020 fourth-down and win-probability models are retired.
- The `model_archive` downloads are retired: ‘cfbfastR’ downloads the
  shared models on first use and caches them under
  `tools::R_user_dir("cfbfastR", "cache")`, refreshing a cached copy
  once it is a day old. The legacy expected-points (`nnet`) and
  field-goal (`mgcv`) models and the punt table no longer ship in the
  package, which drops the `mgcv` and `nnet` dependencies and adds
  `arrow` (to read the punt distribution).
- [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  loads seasons from 2004 on (it refused anything before 2014): the
  shared models cover 2004 on. Seasons from 2014 on are still
  [`cfbfastR::load_cfb_pbp()`](https://cfbfastR.sportsdataverse.org/reference/load_cfb_pbp.html)
  play-by-play; 2004-2013 are
  [`cfbfastR::load_espn_cfb_pbp()`](https://cfbfastR.sportsdataverse.org/reference/load_espn_cfb_pbp.html)
  play-by-play, which keeps its own columns and gains the ones
  [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  scores from. CFBD has no betting lines before 2013, so those seasons
  use ESPN’s line (and are not looked up on CFBD), and a game without
  one (every 2004 game) is left unscored rather than given the 2.5-point
  placeholder spread. sportsdataverse-py’s own decision columns in that
  play-by-play (`fourth_down_recommendation`, `go_wp_diff`, …) are
  dropped. Team names are ESPN display names (“Ohio State Buckeyes”)
  before 2014 and CFBD school names from 2014 on, so a call spanning
  both needs a name crosswalk before grouping by team, and
  `penalty_text`, logical in CFBD play-by-play, becomes
  `"TRUE"`/`"FALSE"` text next to ESPN’s penalty text. A game with an
  ESPN spread but no total is scored on sportsdataverse-py’s 55.5
  placeholder total, as sportsdataverse-py scores it (66 of the 608 2010
  games with a spread, 28 of 848 in 2013). 2013 games use CFBD’s line
  where there is one, as 2014 on do, so their numbers can differ from
  sportsdataverse-py’s, which use ESPN’s. A season before 2004 or after
  the current year is an error; a repeated season is loaded once.
- [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  keeps a column named `index` (the play index
  [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  returns); it used to overwrite and drop it.
- [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  reads a `season` column: the fourth-down and field-goal models take
  the season’s rule era. A play without one is scored as a
  current-season game, with a warning.
  [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  now returns `season`.
- `spread` keeps its convention (the CFBD home line, negative when the
  home team is favored). `half` is no longer read.
  `pos_team_receives_2H_kickoff` is still required: ‘cfbfastR’ reads it
  for the second-half win probability and leaves the decision columns
  `NA` without it.
- [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  names any of its required columns that are missing, warns instead of
  returning silent `NA`s when the models return nothing for a scorable
  play or `punt_wp` is missing where punting is an option (usually a
  failed download), and replaces decision columns the input already has
  (grouped or not) rather than suffixing them.
- [`cfb4th_clear_cache()`](https://cfb4th.sportsdataverse.org/reference/cfb4th_clear_cache.md)
  clears the ‘cfbfastR’ model cache
  ([`cfbfastR::cfb_clear_model_cache()`](https://cfbfastR.sportsdataverse.org/reference/cfb_clear_model_cache.html))
  and removes the folder cfb4th 0.2.0 cached its models in. Its `type`
  argument is deprecated: it is ignored, with a warning, and everything
  is cleared. The `cfb4th.force_cache` option is no longer used.

## cfb4th 0.2.0

- Prepared for CRAN but not submitted; 0.3.0 is the first CRAN release.
- [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  ranks the betting-line providers CFBD now serves (Bovada, then
  DraftKings, then ESPN Bet), so a game without a Bovada line gets a
  fixed choice instead of whichever unranked book came first.
- Model loading now mirrors `nfl4th`. The expected-points and field-goal
  models ship with the package (the field-goal model refreshed to the
  copy on `cfbfastR-data`), so nothing is downloaded when the package is
  attached. The two `xgboost` models (fourth-down conversion and win
  probability), 17 MB together, are no longer bundled: each is
  downloaded from the package’s `model_archive` GitHub release the first
  time it is needed and cached under
  `tools::R_user_dir("cfb4th", "cache")`; the new
  [`cfb4th_clear_cache()`](https://cfb4th.sportsdataverse.org/reference/cfb4th_clear_cache.md)
  forces a fresh download. The installed package shrinks from 17 MB to
  about 2 MB, and a failed download is one informative error instead of
  a failure inside a model call.
- [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  requests the ESPN game summary over HTTPS.
- [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  errors clearly unless `df` is one row with `game_id`, `home_team` and
  `away_team`. Before, an empty input (what
  [`cfbfastR::cfbd_game_info()`](https://cfbfastR.sportsdataverse.org/reference/cfbd_game_info.html)
  returns when the CFBD API rejects the key) gave a data frame with no
  columns, so the caller failed later with “Column `desc` doesn’t
  exist”.
- The model cache is kept in a folder named after the package version,
  and caching a model removes the caches of other versions, so an
  upgrade never leaves stale models behind. Caching a model now prints
  where it was saved, and the model download allows at least 300
  seconds.
- The
  [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  example now runs (under `\donttest`). The
  [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  example runs only in an interactive session with a CFBD API key set:
  scoring one season’s ~10,000 fourth downs takes about a minute.
- [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  works again with ‘cfbfastR’ 3.x, whose play-by-play already has
  `spread` and `over_under` columns: they are replaced by the
  provider-ranked betting lines instead of being split into `.x`/`.y`
  columns, which made
  [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  fail. A provider with a spread is preferred, the play-by-play’s own
  line fills in where the chosen provider has none, and `provider` /
  `formatted_spread` describe the line used.
- [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  no longer fails with “Column `provider` not found” when the CFBD API
  returns no betting lines.
  [`cfbfastR::cfbd_betting_lines()`](https://cfbfastR.sportsdataverse.org/reference/cfbd_betting_lines.html)
  returns an empty data frame on any API error, a rate limit (HTTP 429)
  included;
  [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  now warns and keeps the play-by-play’s own spread and over/under.
  Lines without a `provider` column are ranked on spread alone, with a
  warning and `provider` set to `NA`.
  [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  likewise tolerates games with no ESPN betting lines.
- [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  gives a clear error when a season’s play-by-play is empty, and
  [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md)
  returns `NA` probabilities (with a warning, for a non-empty input)
  instead of failing when no play can be scored.
- The
  [`cfb4th_clear_cache()`](https://cfb4th.sportsdataverse.org/reference/cfb4th_clear_cache.md)
  example uses a temporary cache folder, so it no longer deletes the
  user’s cached models.
- `dplyr (>= 1.0.0)` is required, for
  [`any_of()`](https://tidyselect.r-lib.org/reference/all_of.html).
  `cli` is a new import.
- Removed unused suggested packages (`future`, `gt`, `rmarkdown`,
  `tictoc`, `tidyselect`, `tidyverse`).

## cfb4th 0.1.2

- Tidy-select and data-masking fixes to reduce notes/warnings/errors for
  checks
- Load [cfbfastR](https://cfbfastR.sportsdataverse.org/) models in the
  same way that the package does (from URL)

## cfb4th 0.1.1

- Re-categorized some plays as unknown (i.e., `NA`) `go`: Penalties and
  Timeouts
- Fixed bug with 4th down plays inside own 10 not simulating failed go
  for it plays correctly
- Fixed bug with some plays having negative timeouts remaining, creating
  strange results
- Improved timeout detection in
  [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  and renamed some columns to better match cfbfastR
- Implemented 2-pt conversion handling. The model no longer assumes a
  touchdown is worth 7 points

## cfb4th 0.1.0

- Release as package
