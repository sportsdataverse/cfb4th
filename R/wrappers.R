################################################################################
# Author: Ben Baldwin, Sebastian Carl, Jared Lee
# Purpose: Top-Level function made available through the package
# Code Style Guide: styler::tidyverse_style()
################################################################################

#' Get 4th down decision probabilities
#'
#' @description Get various probabilities associated with each option on 4th downs (go
#' for it, kick field goal, punt).
#'
#' @details Each option is scored as a win probability with the shared
#' SportsDataverse models -- the fourth-down yards-gained model and the
#' expected-points, win-probability and field-goal models of the
#' `cfb_model_artifacts` release of sportsdataverse-data, and its punt
#' end-yardline distribution -- by the fourth-down surface of 'cfbfastR', so a
#' play gets the same numbers here as in 'cfbfastR' play-by-play. The models
#' are downloaded the first time they are needed and cached by 'cfbfastR'; see
#' [cfb4th_clear_cache()].
#'
#' `df` needs the columns `home`, `pos_team`, `spread`, `over_under`, `period`,
#' `TimeSecsRem`, `adj_TimeSecsRem`, `down`, `distance`, `yards_to_goal`,
#' `pos_score_diff_start`, `pos_team_receives_2H_kickoff`,
#' `pos_team_timeouts_rem_before` and `def_pos_team_timeouts_rem_before`, and
#' should have `season`.
#'
#' * `pos_team_receives_2H_kickoff` is `1` when the team with the ball receives
#'   the second-half kickoff and `0` otherwise ([get_4th_plays()] builds it).
#'   'cfbfastR' reads it for first-half plays and leaves the decision columns
#'   `NA` without it.
#' * `spread` is the home team's line in the CFBD convention: negative when the
#'   home team is favored (`-7` is the home team giving seven points).
#'   `over_under` is the game total.
#' * `season` sets the rule era the fourth-down and field-goal models read
#'   (seasons through 2006, 2007-2013, 2014-2020, and 2021 on). A play without
#'   one is scored as a current-season game, with a warning.
#' * Without a `type` column, `df` is taken to be 'cfbfastR' play-by-play and
#'   only the 4th downs in regulation with more than 30 seconds left, a
#'   `spread`, a `pos_team` and `yards_to_goal` > 0 are scored. With one (as
#'   from [get_4th_plays()]), every row is scored as a 4th down.
#'
#' Every column of `df` comes back unchanged, `index` included, except a
#' column named `.cfb4th_row`: that is the key the scores are joined back on,
#' and it is dropped.
#'
#' A play is left `NA` where 'cfbfastR' does not score it: with 30 seconds or
#' fewer left in the game (`adj_TimeSecsRem`), at `yards_to_goal` 0 or 100, or
#' without a pre-game line. `punt_wp` is `NA` inside the opponent's 31, where
#' the punt distribution has no data, and `go_boost` then compares going for it
#' with the field goal. A warning says so if nothing could be scored, or if
#' `punt_wp` is missing where the punt distribution applies (both usually a
#' failed model download).
#'
#' @param df A data frame of decisions to be computed for.
#' @return The input data frame with the following columns added (any
#'   existing columns of these names are replaced):
#' \describe{
#' \item{go_boost}{Gain (or loss) in win prob associated with choosing to go for it (percentage points).}
#' \item{first_down_prob}{Probability of earning a first down if going for it on 4th down.}
#' \item{wp_fail}{Win probability in the event of a failed 4th down attempt.}
#' \item{wp_succeed}{Win probability in the event of a successful 4th down attempt.}
#' \item{go_wp}{Average win probability when going for it on 4th down.}
#' \item{fg_make_prob}{Probability of making field goal.}
#' \item{miss_fg_wp}{Win probability in the event of a missed field goal.}
#' \item{make_fg_wp}{Win probability in the event of a made field goal.}
#' \item{fg_wp}{Average win probability when attempting field goal.}
#' \item{punt_wp}{Average win probability when punting.}
#' }
#' If no play can be scored (a 4th down in regulation with more than 30
#' seconds left, a `spread`, a `pos_team` and `yards_to_goal` > 0), the input
#' is returned with these columns `NA`, with a warning unless it has no rows.
#' @export
#' @examplesIf interactive()
#'  play <-
#'   tibble::tibble(
#'     # Game Info
#'     season = 2024,
#'     home = "Utah",
#'     away = "BYU",
#'     pos_team = "Utah",
#'     def_pos_team = "BYU",
#'     spread = -7,
#'     over_under = 55,
#'
#'     # Situation Info
#'     half = 2,
#'     period = 3, # Quarter
#'     TimeSecsRem = 900, # Half Seconds Remaining
#'     adj_TimeSecsRem = 900, # Game Seconds Remaining
#'     down = 4,
#'     distance = 4,
#'     yards_to_goal = 40,
#'     pos_score_diff_start = 7,
#'
#'     pos_team_receives_2H_kickoff = 1,
#'     pos_team_timeouts_rem_before = 3,
#'     def_pos_team_timeouts_rem_before = 3
#'
#'   )
#'
#'  # the models are downloaded the first time they are needed; try() keeps
#'  # the example from failing without network
#'  try(cfb4th::add_4th_probs(play))

add_4th_probs <- function(df) {

  # recomputed, so a frame that already has them (cfbfastR play-by-play has an
  # `fg_make_prob` of its own) gets them replaced rather than suffixed; a
  # grouping on one of them would keep it, so the frame is ungrouped first.
  # Rows are matched back on a private key, so a column of the caller's own
  # (the `index` of get_4th_plays()) comes back untouched.
  original_df <- df %>%
    dplyr::ungroup() %>%
    dplyr::select(-dplyr::any_of(prob_cols))
  original_df[[row_key]] <- seq_len(nrow(original_df))

  modified_df <- original_df
  if (nrow(original_df) > 0 && !"type" %in% names(df)) {
    # message("type not found. Assuming an cfbfastR df and doing necessary cleaning . . .")
    require_cols(original_df, filter_cols)
    modified_df <- original_df %>%
      dplyr::filter(.data$down == 4) %>%
      prepare_cfbfastr_data()
  }

  # nothing to score: return the input with the probability columns as NA
  # instead of failing inside a model call
  if (nrow(modified_df) == 0) {
    if (nrow(original_df) > 0) {
      cli::cli_warn(c(
        "None of the {nrow(original_df)} play{?s} can be scored.",
        "i" = "Scored plays are 4th downs in regulation, with more than 30 seconds left, a {.field spread}, a {.field pos_team} and {.field yards_to_goal} > 0."
      ))
    }
    for (col in prob_cols) original_df[[col]] <- rep(NA_real_, nrow(original_df))
    return(dplyr::select(original_df, -dplyr::all_of(row_key)))
  }

  require_cols(modified_df, scoring_cols)

  # message("Performing final preparation . . .")
  df <- modified_df %>%
    prepare_df()

  message(glue::glue("Computing probabilities for {nrow(df)} plays. . ."))
  probs <- score_fourth_downs(df)
  probs[[row_key]] <- df[[row_key]]

  original_df %>%
    dplyr::left_join(probs, by = row_key) %>%
    dplyr::select(-dplyr::all_of(row_key))

}

# the row key add_4th_probs() joins the scores back on
row_key <- ".cfb4th_row"

# the columns prepare_cfbfastr_data() filters a cfbfastR frame on
filter_cols <- c(
  "down", "adj_TimeSecsRem", "TimeSecsRem", "period", "pos_team", "spread",
  "yards_to_goal"
)

require_cols <- function(df, cols) {
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "{.arg df} is missing {length(missing_cols)} column{?s} needed to score it: {.field {missing_cols}}.",
      "i" = "See {.help cfb4th::add_4th_probs} for the columns and their conventions."
    ))
  }
  invisible(df)
}


#' Load calculated 4th down probabilities from `cfbfastR` data
#'
#' @description Load calculated 4th down probabilities from `cfbfastR` data.
#'
#' @param seasons Seasons to load, 2004 through the current year (a repeated
#'   season is loaded once). Seasons from 2014 on are
#'   [cfbfastR::load_cfb_pbp()] play-by-play. Earlier seasons are
#'   [cfbfastR::load_espn_cfb_pbp()] play-by-play, which keeps its own columns
#'   and gets the ones `add_4th_probs()` scores from (`home`, `spread`,
#'   `over_under`, `TimeSecsRem`, `adj_TimeSecsRem`, `yards_to_goal`,
#'   `pos_team_receives_2H_kickoff`, the two timeout counts and `play_type`)
#'   from its `start.*` situation, ESPN line and `type.text` columns. CFBD has
#'   no betting lines before 2013, so those seasons are scored on ESPN's line
#'   (`provider` is `NA`), and a game without one is not scored. A call that
#'   spans 2013 and 2014 binds the two schemas: team names are ESPN display
#'   names ("Ohio State Buckeyes") before 2014 and CFBD school names after, and
#'   a column that is character in one schema and not the other is character.
#' @return `cfbfastR` data on 4th downs with the `add_4th_probs()` columns added and also the following:
#' \describe{
#' \item{go}{100 if a team went for it on 4th down, 0 otherwise. It's 100 and 0 as a convenience for obtaining percent of times going for it.}
#' }
#' `spread` and `over_under` come from the CFBD betting lines, one per game
#' ranked by `provider`, with the play-by-play's own line where CFBD has none.
#' If CFBD returns no lines, or lines without a provider, a warning says so
#' and `provider` is `NA`.
#' @export
#' @examplesIf interactive() && cfbfastR::has_cfbd_key()
#' # interactive only: one season is the smallest call, and scoring its ~10,000
#' # fourth downs (mostly the field-goal model) takes about a minute of CPU.
#' # The betting lines come from the CFBD API, which needs a CFBD_API_KEY.
#' try(cfb4th::load_4th_pbp(2020))

load_4th_pbp <- function(seasons) {

  if (!is.numeric(seasons) || length(seasons) == 0 || anyNA(seasons) ||
      any(!is.finite(seasons)) || any(seasons != round(seasons)) ||
      min(seasons) < first_espn_season || max(seasons) > default_season()) {
    cli::cli_abort(c(
      "{.arg seasons} must be whole-number seasons from {first_espn_season} to {default_season()}.",
      "i" = "The shared fourth-down models and the published play-by-play start in {first_espn_season}."
    ))
  }

  # this is less likely to result in crashes due to memory
  purrr::map(unique(seasons), ~{
    season <- .x
    message(glue::glue("Loading season {season}"))
    bets <- season_betting_lines(season)
    pbp <- load_season_pbp(season)
    if (NROW(pbp) == 0) {
      cli::cli_abort(c(
        "No {.pkg cfbfastR} play-by-play was found for season {season}.",
        "i" = "Check your network connection, or whether the season is published yet."
      ))
    }
    # cfbfastR >= 3 pbp already carries a line (spread, over_under, provider,
    # formatted_spread). The provider-ranked line replaces it, so the
    # metadata describes the line used, and the pbp's own spread/over_under
    # fill in where that line has none.
    pbp %>%
      dplyr::rename(dplyr::any_of(c(pbp_spread = "spread", pbp_over_under = "over_under"))) %>%
      dplyr::select(-dplyr::any_of(c("provider", "formatted_spread"))) %>%
      dplyr::left_join(bets, by = "game_id") %>%
      fill_line("spread") %>%
      fill_line("over_under") %>%
      cfb4th::add_4th_probs() %>%
      return()
  }) %>%
    bind_seasons() %>%
    dplyr::mutate(
      # choice <- dplyr::case_when(
      #   # football to punt
      #   fullInput$play_type %in% c("Blocked Punt", "Punt","Safety",
      #                              "Blocked Punt Touchdown","Punt Return Touchdown") ~ "Punt",
      #   # field goal
      #   fullInput$play_type %in% c("Field Goal Good", "Field Goal Missed","Blocked Field Goal") ~ "Field goal attempt",
      #   # go for it
      #   fullInput$play_type %in% c("Pass Incompletion", "Pass Reception", "Passing Touchdown",
      #                              "Rush", "Rushing Touchdown", "Sack","Interception",
      #                              "Fumble Recovery (Opponent)","Pass Interception Return",
      #                              "Fumble Return Touchdown") ~ "Go for it",
      #   # penalty
      #   fullInput$play_type %in% c("Penalty") ~ "Penalty",
      #   TRUE ~ ""
      # ),
      go = ifelse(

        (.data$rush == 1 | .data$pass == 1),# & !play_type_nfl %in% c("PUNT", "FIELD_GOAL"),
        100, 0
      ),
      # Penalties and Timeouts are NA
      go = ifelse(
        .data$play_type %in% c("Timeout","Penalty"),
        NA_integer_, .data$go
      )
      # if it's an aborted snap in punt formation, call it a punt
      # go = ifelse(
      #   aborted_play == 1 & stringr::str_detect(desc, "Punt formation"),
      #   0, go
      # )
    ) %>%
    return()

}


# cfbfastR's CFBD play-by-play (load_cfb_pbp()) starts in 2014; its ESPN
# play-by-play (load_espn_cfb_pbp()), scored with the same shared models,
# reaches back to 2004. CFBD's betting lines start in 2013.
first_cfbd_season <- 2014
first_espn_season <- 2004
first_cfbd_line_season <- 2013

load_season_pbp <- function(season) {
  if (season >= first_cfbd_season) {
    return(cfbfastR::load_cfb_pbp(season))
  }
  espn_to_cfbfastr(cfbfastR::load_espn_cfb_pbp(season))
}

# Binds the seasons' frames. The CFBD and ESPN play-by-play share some column
# names with different types; numeric, integer and logical combine, but a
# column that is character in one season and not in another (`penalty_text`)
# is bound as character.
bind_seasons <- function(frames) {
  cols <- unique(unlist(lapply(frames, names)))
  for (col in cols) {
    present <- Filter(function(f) col %in% names(f), frames)
    chr <- vapply(present, function(f) is.character(f[[col]]), logical(1))
    if (any(chr) && !all(chr)) {
      frames <- lapply(frames, function(f) {
        if (col %in% names(f)) f[[col]] <- as.character(f[[col]])
        f
      })
    }
  }
  dplyr::bind_rows(frames)
}

# Adds the cfbfastR columns add_4th_probs() and the `go` flag read to ESPN
# play-by-play, from the play's start state:
#   * `home` takes the name format of `pos_team` (ESPN's display name), so
#     `pos_team == home` holds exactly when ESPN's `start.is_home` does;
#   * ESPN's `homeTeamSpread` is positive when the home team is favored, the
#     opposite of the CFBD home line cfb4th takes;
#   * a game without an ESPN line has sportsdataverse-py's placeholders (a
#     2.5-point home favorite, a 55.5 total) with `gameSpreadAvailable` FALSE,
#     and gets NA instead, so it is not scored (CFBD's lines start in 2013, and
#     no 2004 game has an ESPN line);
#   * a game with a spread but no ESPN total also carries the 55.5 placeholder,
#     and `overUnderAvailable`, which would say so, is not filled in (NA), so
#     that game is scored on 55.5, as sportsdataverse-py scores it; a FALSE
#     flag gets NA;
#   * sportsdataverse-py's own decision columns, which add_4th_probs() does not
#     recompute, are dropped: they were scored on the placeholder line where
#     there is no ESPN line.
espn_to_cfbfastr <- function(pbp) {
  if (NROW(pbp) == 0) return(pbp)
  # a season built without a flag reads as unknown: no spread flag, no score
  for (flag in c("gameSpreadAvailable", "overUnderAvailable")) {
    if (!flag %in% names(pbp)) pbp[[flag]] <- NA
  }
  pbp %>%
    dplyr::select(-dplyr::any_of(sdvpy_decision_cols)) %>%
    dplyr::mutate(
      home = ifelse(.data$start.is_home, .data$pos_team, .data$def_pos_team),
      spread = ifelse(.data$gameSpreadAvailable %in% TRUE, -.data$homeTeamSpread, NA_real_),
      over_under = ifelse(
        .data$gameSpreadAvailable %in% TRUE & !.data$overUnderAvailable %in% FALSE,
        .data$overUnder, NA_real_
      ),
      TimeSecsRem = .data$start.TimeSecsRem,
      adj_TimeSecsRem = .data$start.adj_TimeSecsRem,
      yards_to_goal = .data$start.yardsToEndzone,
      pos_team_receives_2H_kickoff = as.numeric(.data$start.pos_team_receives_2H_kickoff),
      pos_team_timeouts_rem_before = .data$start.posTeamTimeouts,
      def_pos_team_timeouts_rem_before = .data$start.defPosTeamTimeouts,
      play_type = .data$type.text
    )
}

# sportsdataverse-py's fourth-down decision columns that are not prob_cols
sdvpy_decision_cols <- c(
  "go_wp_diff", "fg_wp_diff", "punt_wp_diff", "fourth_down_recommendation",
  "fourth_down_fg_make_prob"
)

# columns add_4th_probs() adds
prob_cols <- c(
  "go_boost", "first_down_prob", "wp_fail", "wp_succeed", "go_wp",
  "fg_make_prob", "miss_fg_wp", "make_fg_wp", "fg_wp", "punt_wp"
)

# betting-line providers, most preferred first; unlisted providers rank last.
# CFBD's 2025 lines come from Bovada, DraftKings and ESPN Bet (ESPN's pickcenter
# spells it "ESPN BET"), so those are listed to keep the pick deterministic.
provider_rank <- c(
  "consensus", "teamrankings", "numberfire", "Caesars",
  "Caesars (Pennsylvania)", "William Hill (New Jersey)", "SugarHouse", "Bovada",
  "DraftKings", "ESPN Bet", "ESPN BET"
)

# One CFBD betting line per game for a season: a provider with a spread
# first, then by provider rank. cfbfastR::cfbd_betting_lines() returns an
# empty data.frame() with no columns on any API error (an HTTP 429 included)
# and its message is hidden here, so an empty response warns and returns no
# lines, and the pbp's own line is used. A response without `provider` is
# ranked on spread alone, with `provider` NA.
season_betting_lines <- function(season) {
  if (season < first_cfbd_line_season) {
    return(tibble::tibble(
      game_id = integer(), provider = character(),
      spread = numeric(), over_under = numeric()
    ))
  }
  bets <- suppressMessages(dplyr::bind_rows(
    cfbfastR::cfbd_betting_lines(year = season),
    cfbfastR::cfbd_betting_lines(year = season, season_type = "postseason")
  ))
  if (NROW(bets) == 0 || !"game_id" %in% names(bets)) {
    cli::cli_warn(c(
      "CFBD returned no betting lines for {season}, so the play-by-play's own {.field spread} and {.field over_under} are used.",
      "i" = "The CFBD API may be rate-limiting (HTTP 429); try again later."
    ))
    return(tibble::tibble(
      game_id = integer(), provider = character(),
      spread = numeric(), over_under = numeric()
    ))
  }
  if (!"provider" %in% names(bets)) {
    cli::cli_warn(c(
      "CFBD's betting lines for {season} have no {.field provider} column.",
      "i" = "Each game's first line with a spread is used, and {.field provider} is {.val NA}."
    ))
    bets$provider <- NA_character_
  }
  for (col in c("spread", "over_under")) {
    if (!col %in% names(bets)) bets[[col]] <- NA_real_
  }
  bets %>%
    dplyr::mutate(
      game_id = as.integer(.data$game_id),
      spread = suppressWarnings(as.numeric(.data$spread)),
      over_under = suppressWarnings(as.numeric(.data$over_under))
    ) %>%
    dplyr::group_by(.data$game_id) %>%
    dplyr::arrange(
      is.na(.data$spread), factor(.data$provider, provider_rank),
      .by_group = TRUE
    ) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(provider = as.character(.data$provider)) %>%
    dplyr::select(
      "game_id", "provider", "spread", "over_under",
      dplyr::any_of("formatted_spread")
    )
}

# `col` from the joined betting line, falling back to the pbp's own value
# (`pbp_<col>`) where the line has none; drops `pbp_<col>`.
fill_line <- function(df, col) {
  pbp_col <- paste0("pbp_", col)
  if (!col %in% names(df)) df[[col]] <- NA_real_
  if (pbp_col %in% names(df)) {
    df[[col]] <- dplyr::coalesce(df[[col]], as.numeric(df[[pbp_col]]))
    df[[pbp_col]] <- NULL
  }
  df
}
