# GitHub Copilot Instructions – cfb4th

These instructions tell GitHub Copilot (and other AI coding assistants)
how to write code that fits the `cfb4th` package. They mirror the fuller
[`CLAUDE.md`](https://cfb4th.sportsdataverse.org/CLAUDE.md) development
guide – when the two differ, treat `CLAUDE.md` and the current tests as
authoritative.

## Package summary

`cfb4th` estimates outcomes of NCAA-football fourth-down plays and
computes the optimal decision (go / field goal / punt) – the CFB
analogue of [`nfl4th`](https://www.nfl4th.com). It consumes `cfbfastR`
play-by-play and scores it with
[`cfbfastR::cfb_fourth_down_decisions()`](https://cfbfastR.sportsdataverse.org/reference/cfb_fourth_down_decisions.html),
the shared SportsDataverse models of the `cfb_model_artifacts` release.
R \>= 4.1.0, MIT licensed. `main` is the default and release branch.

## Public surface

Five exported functions, four of them driven by
[`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md):

| Function | File | Role |
|----|----|----|
| `add_4th_probs(df)` | `R/wrappers.R` | **Main entry.** Adds go/FG/punt win-prob columns to a 4th-down frame. |
| `get_4th_plays(df)` | `R/get_game_data.R` | Builds the per-play game-state frame [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md) consumes. |
| `load_4th_pbp(seasons)` | `R/wrappers.R` | Season loader; joins betting lines, then calls [`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md). |
| `make_table_data(df)` | `R/table_functions.R` | Formats one play into `gt`-ready table data. |
| `cfb4th_clear_cache(type)` | `R/cache.R` | Wipes the downloaded-model cache. |

Pipeline: `prepare_cfbfastr_data()` -\> `prepare_df()` (both
`R/helpers.R`) -\> `score_fourth_downs()` (`R/decision_functions.R`),
which calls
[`cfbfastR::cfb_fourth_down_decisions()`](https://cfbfastR.sportsdataverse.org/reference/cfb_fourth_down_decisions.html)
once per season. cfb4th does not re-implement the decision surface; a
fix or refit lands in cfbfastR.

## Mandatory conventions

- **Tidy-eval / data-masking.** Use `.data$col` and quoted column names
  in dplyr/tidyr calls. Bare column names raise R CMD check NOTEs; 0.1.2
  was a tidy-select cleanup pass and should not be regressed.
- **Style.** `styler::tidyverse_style()`. `import(dplyr)`, `%>%`
  re-exported from magrittr, plus `importFrom()` for
  [`xgboost::xgb.load`](https://rdrr.io/pkg/xgboost/man/xgb.load.html)
  and
  [`arrow::read_parquet`](https://arrow.apache.org/docs/r/reference/read_parquet.html)
  (installed for cfbfastR, which only Suggests them).
- **Never hand-edit `NAMESPACE` or `man/*.Rd`** – regenerate with
  `devtools::document()`.
- **Never hand-edit `README.md`** – it is knitted from `README.Rmd` via
  `devtools::build_readme()`.
- **Seasons before 2004 are rejected.**
  [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  aborts on them; the shared models and the published play-by-play start
  in 2004. 2004-2013 come from
  [`cfbfastR::load_espn_cfb_pbp()`](https://cfbfastR.sportsdataverse.org/reference/load_espn_cfb_pbp.html)
  through `espn_to_cfbfastr()`.

## The model-loading gotcha (most important thing here)

cfb4th holds no models (`R/sysdata.rda` has only `team_info`). The
fourth-down, EP, WP and FG models and the punt distribution are the
`cfb_model_artifacts` release of sportsdataverse-data, which cfbfastR
downloads on first use and caches under
`tools::R_user_dir("cfbfastR", "cache")`.
[`cfb4th_clear_cache()`](https://cfb4th.sportsdataverse.org/reference/cfb4th_clear_cache.md)
(exported) clears that cache with
[`cfbfastR::cfb_clear_model_cache()`](https://cfbfastR.sportsdataverse.org/reference/cfb_clear_model_cache.html).

## Other gotchas

- **Betting lines are model inputs, not passthroughs.**
  [`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
  pulls `cfbd_betting_lines()` (2013 on; ESPN’s line before),
  factor-ranks providers, and slices one spread/OU per `game_id`. Both
  feed the WP model.
- **`cfbfastR (>= 3.1.0)` is a hard dependency** and the pbp schema
  (down, yards_to_goal, timeouts, `pos_team`, the 2H-kickoff flag) must
  match what `prepare_cfbfastr_data()` expects. Upstream column drift
  breaks prep.
- Two-point conversions are modelled; do not reintroduce an assumption
  that a touchdown is worth exactly 7.

## Testing

`devtools::test()` – testthat edition 3, `tests/testthat/test-basic.R`.
Run `devtools::check()` before opening a PR.

## Documentation

`_pkgdown.yml` is the docs config (bootstrap 5); its reference groups
list the four exports, so a new export needs an entry there. Update
`NEWS.md` under the current version heading for user-facing changes.

## Commits

- Use [Conventional Commits](https://www.conventionalcommits.org/)
  (`feat:`, `fix:`, `docs:`, `test:`, `refactor:`, `chore:`). Use
  `type!:` or a `BREAKING CHANGE:` footer for breaking changes.
- **Never** add AI tools as commit co-authors. Omit any `Co-Authored-By`
  trailer that references an AI assistant.

## Cheat sheet

There is a printable two-page reference for this package at
<https://sportsdataverse.org/cheatsheets/sdvplotR-cfb4th-cfbseedR.pdf>,
one of [a set covering every SportsDataverse
package](https://sportsdataverse.org/cheatsheets). Keep it in mind when
adding or renaming an exported function: the sheet is a hand-built
canvas, so a surface change means the sheet needs a revision too.
