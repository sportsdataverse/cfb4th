#' @import dplyr
#' @importFrom xgboost xgb.load
#' @importFrom arrow read_parquet
NULL

# The fourth-down decision surface: cfbfastR's, scored with the shared
# SportsDataverse models.
#
# cfb4th <= 0.2.0 carried its own lineage: a 2014-2020 fourth-down model and a
# win-probability model on this repository's `model_archive` release, plus the
# legacy cfbfastR-data EP (nnet) and FG (mgcv) models in R/sysdata.rda. Every
# other SportsDataverse surface scores one set of models instead -- the
# `cfb_model_artifacts` release of sportsdataverse-data (fd_model.ubj,
# wp_spread.ubj, ep_model.ubj, fg_model.ubj, punt_distribution.parquet, listed
# in its MANIFEST.json), read by both cfbfastR and sportsdataverse-py.
#
# cfb4th does not re-implement that surface. cfbfastR (>= 3.1.0) already
# ports it -- the go branch's 76-class yards-gained expansion, the FG make/miss
# blend, the punt end-yardline distribution and the kneel-out clamps -- and
# downloads and caches the models. Calling it means a play scored here and the
# same play in cfbfastR's play-by-play get the same numbers, and a fix or a
# refit lands in both at once.
#
# cfbfastR keeps the surface internal (`.pbp_add_fourth_down()`), so it is
# reached with `:::`. Both packages have the same maintainer, which is the case
# R CMD check accepts for `:::` into another package; the cfbfastR version floor
# in DESCRIPTION and the parity test in tests/testthat pin the contract.
#
# xgboost and arrow are imported above although cfb4th calls neither: cfbfastR
# scores the models with xgboost and reads the punt distribution with arrow,
# but only Suggests both. Without xgboost no option could be scored, and
# without arrow cfbfastR leaves `punt_wp` NA -- `go_boost` would then compare
# going for it against the field goal alone. Importing them guarantees both
# are installed.

# The columns cfbfastR's fourth-down state is built from. `is_home` is derived
# by cfbfastR from `pos_team == home`, and the implied team total too. The
# second-half kickoff flag is not: cfbfastR returns NA decision columns without
# it rather than guessing it from `is_home`.
scoring_cols <- c(
  "home", "pos_team", "spread", "over_under",
  "period", "TimeSecsRem", "adj_TimeSecsRem",
  "down", "distance", "yards_to_goal", "pos_score_diff_start",
  "pos_team_receives_2H_kickoff",
  "pos_team_timeouts_rem_before", "def_pos_team_timeouts_rem_before"
)

# cfbfastR's fourth-down surface, for one season of plays. A separate function
# so tests can mock it.
cfbfastr_fourth_down <- function(df, season) {
  cfbfastR:::.pbp_add_fourth_down(df, season = season)
}

# Score prepared plays (prepare_df()) and return the prob_cols, one row per
# play. cfbfastR takes the season as a scalar (it sets the rule-era features of
# the fourth-down and field-goal models), so plays are scored season by season.
score_fourth_downs <- function(df) {
  n <- nrow(df)
  out <- as.data.frame(stats::setNames(
    replicate(length(prob_cols), rep(NA_real_, n), simplify = FALSE),
    prob_cols
  ))
  plays <- as.data.frame(df[, scoring_cols, drop = FALSE])
  for (s in unique(df$season)) {
    rows <- which(df$season == s)
    res <- cfbfastr_fourth_down(plays[rows, , drop = FALSE], season = s)
    # cfbfastR namespaces the field-goal make probability, because its
    # play-by-play already has an `fg_make_prob` (the attempted kick's); cfb4th
    # keeps its documented name
    names(res)[names(res) == "fourth_down_fg_make_prob"] <- "fg_make_prob"
    for (col in prob_cols) out[[col]][rows] <- res[[col]]
  }

  # A play cfbfastR does not score (no pre-game line, 30 seconds or fewer left
  # in the half, the ball on a goal line) is NA by design. If none of the plays
  # it would score came back scored, the models were not there.
  eligible <- stats::complete.cases(plays) &
    plays$adj_TimeSecsRem > 30 & plays$period <= 4 &
    plays$yards_to_goal > 0 & plays$yards_to_goal < 100
  scored <- !is.na(out$go_wp) | !is.na(out$fg_wp) | !is.na(out$punt_wp)
  if (any(eligible) && !any(scored[eligible])) {
    n_eligible <- sum(eligible)
    cli::cli_warn(c(
      "None of the {n_eligible} play{?s} with complete inputs could be scored by {.pkg cfbfastR}'s fourth-down models.",
      "i" = "The models are downloaded from the {.val cfb_model_artifacts} release of sportsdataverse-data on first use; check your network connection.",
      "i" = "A failed download is remembered for the session: run {.code cfbfastR::cfb_clear_model_cache()} before trying again."
    ))
  }

  # The punt distribution is a separate download from the boosters, so it can
  # fail alone: `punt_wp` is then NA where the distribution covers the spot
  # (yards_to_goal 31-99) and `go_boost` compares going for it with the field
  # goal only. Inside the 31 that is by design; here it is not.
  no_punt <- eligible & scored & is.na(out$punt_wp) & plays$yards_to_goal >= 31
  if (any(no_punt)) {
    n_no_punt <- sum(no_punt)
    cli::cli_warn(c(
      "{.field punt_wp} could not be scored for {n_no_punt} play{?s} where punting is an option, so {?its/their} {.field go_boost} compares going for it with the field goal only.",
      "i" = "{.pkg cfbfastR} reads the punt distribution with {.pkg arrow} from the {.val cfb_model_artifacts} release; check your network connection, then run {.code cfbfastR::cfb_clear_model_cache()} and try again."
    ))
  }
  out
}
