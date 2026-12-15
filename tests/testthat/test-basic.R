source("helper.R")

test_that("Calculate one play", {
  # add_4th_probs relies on model downloads. Better skip this on cran
  testthat::skip_on_cran()
  testthat::skip_if_offline()

  probs <- suppressMessages(cfb4th::add_4th_probs(play))

  # positive go boost
  testthat::expect_gt(probs$go_boost, 0)

})

test_that("Make the table", {
  # add_4th_probs relies on model downloads. Better skip this on cran
  testthat::skip_on_cran()
  testthat::skip_if_offline()

  probs <- suppressMessages(cfb4th::add_4th_probs(play))
  table <- cfb4th::make_table_data(probs)

  fg_row <- table %>% dplyr::filter(choice == "Field goal attempt")
  go_row <- table %>% dplyr::filter(choice == "Go for it")

  # succeeding is better than failing
  testthat::expect_gt(go_row$success_wp, go_row$fail_wp)
  testthat::expect_gt(fg_row$success_wp, fg_row$fail_wp)

})

# a stand-in for cfbfastR's fourth-down surface: records what it was given and
# returns its columns, with recognizable values
fake_surface <- function(calls) {
  function(df, season) {
    calls$df <- c(calls$df, list(df))
    calls$season <- c(calls$season, season)
    n <- nrow(df)
    out <- df
    for (col in c("go_wp", "first_down_prob", "wp_succeed", "wp_fail",
                  "fourth_down_fg_make_prob", "make_fg_wp", "miss_fg_wp",
                  "fg_wp", "punt_wp", "go_boost")) {
      out[[col]] <- rep(season / 1e4, n)
    }
    out$fourth_down_recommendation <- rep("go", n)
    out
  }
}

test_that("add_4th_probs() scores through cfbfastR's surface, one season at a time", {
  calls <- new.env()
  testthat::local_mocked_bindings(cfbfastr_fourth_down = fake_surface(calls), .package = "cfb4th")

  plays <- dplyr::bind_rows(
    dplyr::mutate(play, season = 2019),
    dplyr::mutate(play, season = 2024, pos_team_timeouts_rem_before = -1),
    dplyr::mutate(play, season = 2019, yards_to_goal = 10)
  )
  plays$is_home <- 0   # cfbfastR derives is_home from pos_team == home
  plays$go_wp <- 99    # an existing decision column is replaced, not suffixed
  out <- suppressMessages(cfb4th::add_4th_probs(plays))

  testthat::expect_equal(calls$season, c(2019, 2024))
  testthat::expect_named(calls$df[[1]], cfb4th:::scoring_cols)
  testthat::expect_equal(calls$df[[1]]$yards_to_goal, c(40, 10))
  # the spread goes to cfbfastR untouched, in the CFBD home-line convention
  testthat::expect_equal(calls$df[[1]]$spread, c(-7, -7))
  # a negative timeout count is reset to 3
  testthat::expect_equal(calls$df[[2]]$pos_team_timeouts_rem_before, 3)

  testthat::expect_equal(nrow(out), 3)
  testthat::expect_false(any(grepl("[.](x|y)$", names(out))))
  testthat::expect_equal(out$go_wp, c(0.2019, 0.2024, 0.2019))
  # cfbfastR's namespaced field-goal column comes back under cfb4th's name
  testthat::expect_equal(out$fg_make_prob, c(0.2019, 0.2024, 0.2019))
  testthat::expect_false("fourth_down_fg_make_prob" %in% names(out))
  testthat::expect_true(all(cfb4th:::prob_cols %in% names(out)))
})

test_that("a play without a season is scored as a current-season game, with a warning", {
  calls <- new.env()
  testthat::local_mocked_bindings(
    cfbfastr_fourth_down = fake_surface(calls),
    default_season = function() 2026L,
    .package = "cfb4th"
  )
  no_season <- dplyr::select(play, -"season")

  testthat::expect_warning(
    out <- suppressMessages(cfb4th::add_4th_probs(no_season)),
    "no .*season"
  )
  testthat::expect_equal(calls$season, 2026)
  testthat::expect_false("season" %in% names(out))
})

test_that("add_4th_probs() names the columns it is missing", {
  testthat::expect_error(
    cfb4th::add_4th_probs(dplyr::select(play, -"over_under", -"spread")),
    "spread"
  )
  testthat::expect_error(
    suppressMessages(cfb4th::add_4th_probs(dplyr::select(play, -"over_under"))),
    "over_under"
  )
  # a frame with nothing to score keeps its NA return, whatever the models
  # would have needed
  third_down <- dplyr::select(play, -"over_under")
  third_down$down <- 3
  testthat::expect_warning(out <- cfb4th::add_4th_probs(third_down), "can be scored")
  testthat::expect_true(is.na(out$go_wp))
})

test_that("a grouping on a decision column does not survive into the result", {
  calls <- new.env()
  testthat::local_mocked_bindings(cfbfastr_fourth_down = fake_surface(calls), .package = "cfb4th")
  grouped <- dplyr::group_by(dplyr::mutate(play, go_wp = 99), .data$go_wp)

  out <- suppressMessages(cfb4th::add_4th_probs(grouped))

  testthat::expect_false(any(grepl("[.](x|y)$", names(out))))
  testthat::expect_equal(out$go_wp, 0.2024)
})

test_that("a missing punt_wp where punting is an option warns", {
  no_punt_surface <- function(df, season) {
    out <- fake_surface(new.env())(df, season)
    out$punt_wp <- NA_real_
    out
  }
  testthat::local_mocked_bindings(cfbfastr_fourth_down = no_punt_surface, .package = "cfb4th")

  # at the opponent's 40 the punt distribution applies
  testthat::expect_warning(
    suppressMessages(cfb4th::add_4th_probs(play)),
    "punt_wp"
  )
  # inside the 31 it does not, so a missing punt_wp is expected
  close <- dplyr::mutate(play, yards_to_goal = 20)
  testthat::expect_no_warning(suppressMessages(cfb4th::add_4th_probs(close)))
})

test_that("plays the models could not score warn instead of returning silent NAs", {
  na_surface <- function(df, season) {
    for (col in c(cfb4th:::prob_cols, "fourth_down_fg_make_prob")) df[[col]] <- NA_real_
    df
  }
  testthat::local_mocked_bindings(cfbfastr_fourth_down = na_surface, .package = "cfb4th")

  testthat::expect_warning(
    out <- suppressMessages(cfb4th::add_4th_probs(play)),
    "could be scored"
  )
  testthat::expect_true(is.na(out$go_wp))

  # a play the models do not score by design (here no pre-game line, from the
  # ESPN path, which is not filtered) is NA without the download warning
  no_line <- play
  no_line$spread <- NA_real_
  no_line$type <- "reg"
  testthat::expect_no_warning(out <- suppressMessages(cfb4th::add_4th_probs(no_line)))
  testthat::expect_true(is.na(out$go_wp))
})

test_that("cfb4th_clear_cache() clears cfbfastR's model cache and cfb4th's old one", {
  root <- tempfile("cfb4th-cache")
  dir.create(file.path(root, "0.2.0"), recursive = TRUE)
  file.create(file.path(root, "0.2.0", "fd_model.rds"))   # what cfb4th 0.2.0 cached
  cleared <- FALSE
  testthat::local_mocked_bindings(cfb4th_cache_root = function() root, .package = "cfb4th")
  testthat::local_mocked_bindings(
    cfb_clear_model_cache = function() cleared <<- TRUE,
    .package = "cfbfastR"
  )

  testthat::expect_true(cfb4th_clear_cache())
  testthat::expect_true(cleared)
  testthat::expect_false(dir.exists(root))

  # `type` is deprecated: it warns, and everything is cleared regardless
  cleared <- FALSE
  testthat::expect_warning(cfb4th_clear_cache("fd_model"), "deprecated")
  testthat::expect_true(cleared)
})

test_that("load_4th_pbp() joins betting lines onto pbp that already has spread/over_under", {
  pbp <- tibble::tibble(
    game_id = c(1L, 2L), spread = c(99, 99), over_under = c(99, 99),
    rush = c(1, 0), pass = c(0, 0), play_type = c("Rush", "Punt")
  )
  lines <- function(year, season_type = "regular", ...) {
    if (season_type != "regular") return(tibble::tibble())
    tibble::tibble(
      game_id = c(1L, 1L, 2L), provider = c("Bovada", "consensus", "Bovada"),
      spread = c("-3", "-7", "2.5"), over_under = c("50", "55", "60")
    )
  }
  testthat::local_mocked_bindings(
    load_cfb_pbp = function(...) pbp, cfbd_betting_lines = lines, .package = "cfbfastR"
  )
  testthat::local_mocked_bindings(add_4th_probs = function(df, ...) df, .package = "cfb4th")

  out <- suppressMessages(cfb4th::load_4th_pbp(2020))

  testthat::expect_false(any(c("spread.x", "spread.y", "over_under.x") %in% names(out)))
  testthat::expect_equal(out$spread, c(-7, 2.5))      # consensus preferred over Bovada
  testthat::expect_equal(out$over_under, c(55, 60))
  testthat::expect_equal(out$provider, c("consensus", "Bovada"))
  testthat::expect_equal(out$go, c(100, 0))
})

test_that("load_4th_pbp() ranks today's books: Bovada, then DraftKings, then ESPN Bet", {
  pbp <- tibble::tibble(game_id = c(1L, 2L), rush = c(1, 0), pass = c(0, 0), play_type = c("Rush", "Punt"))
  lines <- function(year, season_type = "regular", ...) {
    if (season_type != "regular") return(tibble::tibble())
    tibble::tibble(
      game_id = c(1L, 1L, 1L, 2L, 2L), provider = c("ESPN Bet", "DraftKings", "Bovada", "ESPN Bet", "DraftKings"),
      spread = c("-1", "-2", "-3", "4", "5"), over_under = c("40", "41", "42", "50", "51")
    )
  }
  testthat::local_mocked_bindings(
    load_cfb_pbp = function(...) pbp, cfbd_betting_lines = lines, .package = "cfbfastR"
  )
  testthat::local_mocked_bindings(add_4th_probs = function(df, ...) df, .package = "cfb4th")

  out <- suppressMessages(cfb4th::load_4th_pbp(2020))

  testthat::expect_equal(out$provider, c("Bovada", "DraftKings"))
  testthat::expect_equal(out$spread, c(-3, 5))
})

test_that("load_4th_pbp() prefers a provider with a spread and falls back to the pbp line", {
  pbp <- tibble::tibble(
    game_id = c(1L, 2L), spread = c(99, -4), over_under = c(99, 45),
    provider = c("pbp", "pbp"), formatted_spread = c("x", "y"),
    rush = c(1, 0), pass = c(0, 0), play_type = c("Rush", "Punt")
  )
  lines <- function(year, season_type = "regular", ...) {
    if (season_type != "regular") return(tibble::tibble())
    tibble::tibble(
      game_id = c(1L, 1L, 2L), provider = c("consensus", "Bovada", "consensus"),
      spread = c(NA, "-3", NA), over_under = c("55", "50", NA)
    )
  }
  testthat::local_mocked_bindings(
    load_cfb_pbp = function(...) pbp, cfbd_betting_lines = lines, .package = "cfbfastR"
  )
  testthat::local_mocked_bindings(add_4th_probs = function(df, ...) df, .package = "cfb4th")

  out <- suppressMessages(cfb4th::load_4th_pbp(2020))

  testthat::expect_equal(out$spread, c(-3, -4))       # Bovada has a spread; game 2 keeps the pbp line
  testthat::expect_equal(out$over_under, c(50, 45))
  testthat::expect_equal(out$provider, c("Bovada", "consensus"))
  testthat::expect_false(any(c("pbp_spread", "pbp_over_under", "formatted_spread") %in% names(out)))
})

# cfbfastR::cfbd_betting_lines() returns data.frame() on any API error (a 429
# included), as it did on 2026-11-09
test_that("load_4th_pbp() warns and keeps the pbp line when CFBD returns no betting lines", {
  pbp <- tibble::tibble(
    game_id = c(1L, 2L), spread = c(-4, 3), over_under = c(45, 50),
    provider = c("pbp", "pbp"),
    rush = c(1, 0), pass = c(0, 0), play_type = c("Rush", "Punt")
  )
  testthat::local_mocked_bindings(
    load_cfb_pbp = function(...) pbp,
    cfbd_betting_lines = function(...) data.frame(),
    .package = "cfbfastR"
  )
  testthat::local_mocked_bindings(add_4th_probs = function(df, ...) df, .package = "cfb4th")

  testthat::expect_warning(
    out <- suppressMessages(cfb4th::load_4th_pbp(2020)),
    "no betting lines"
  )
  testthat::expect_equal(out$spread, c(-4, 3))
  testthat::expect_equal(out$over_under, c(45, 50))
  testthat::expect_true(all(is.na(out$provider)))
})

test_that("load_4th_pbp() warns and picks a line with a spread when CFBD has no provider column", {
  pbp <- tibble::tibble(
    game_id = c(1L, 2L), spread = c(99, -4), over_under = c(99, 45),
    rush = c(1, 0), pass = c(0, 0), play_type = c("Rush", "Punt")
  )
  lines <- function(year, season_type = "regular", ...) {
    if (season_type != "regular") return(data.frame())
    tibble::tibble(
      game_id = c(1L, 1L, 2L), spread = c(NA, "-3", NA), over_under = c("55", "50", NA)
    )
  }
  testthat::local_mocked_bindings(
    load_cfb_pbp = function(...) pbp, cfbd_betting_lines = lines, .package = "cfbfastR"
  )
  testthat::local_mocked_bindings(add_4th_probs = function(df, ...) df, .package = "cfb4th")

  testthat::expect_warning(
    out <- suppressMessages(cfb4th::load_4th_pbp(2020)),
    "no .*provider"
  )
  testthat::expect_equal(out$spread, c(-3, -4))
  testthat::expect_equal(out$over_under, c(50, 45))
  testthat::expect_true(all(is.na(out$provider)))
})

test_that("load_4th_pbp() errors clearly on an empty play-by-play", {
  testthat::local_mocked_bindings(
    load_cfb_pbp = function(...) data.frame(),
    cfbd_betting_lines = function(...) tibble::tibble(game_id = 1L, provider = "consensus", spread = "-3", over_under = "50"),
    .package = "cfbfastR"
  )
  testthat::expect_error(suppressMessages(cfb4th::load_4th_pbp(2020)), "No .*play-by-play")
})

test_that("add_4th_probs() returns NA probabilities when there is nothing to score", {
  empty <- suppressMessages(cfb4th::add_4th_probs(play[0, ]))
  testthat::expect_equal(nrow(empty), 0)
  testthat::expect_true(all(cfb4th:::prob_cols %in% names(empty)))
  empty_df <- suppressMessages(cfb4th::add_4th_probs(as.data.frame(play)[0, ]))
  testthat::expect_equal(nrow(empty_df), 0)
  testthat::expect_true(all(cfb4th:::prob_cols %in% names(empty_df)))

  third_down <- play
  third_down$down <- 3
  third_down$type <- NULL
  testthat::expect_warning(out <- cfb4th::add_4th_probs(third_down), "can be scored")
  testthat::expect_equal(nrow(out), 1)
  testthat::expect_true(is.na(out$go_wp))
})

test_that("espn_line() ranks by provider and tolerates missing lines", {
  pc <- data.frame(provider.name = c("Bovada", "consensus"), spread = c(-3, -7), overUnder = c(50, 55))
  testthat::expect_equal(cfb4th:::espn_line(pc)$spread, -7)
  testthat::expect_true(is.na(cfb4th:::espn_line(NULL)$spread))
  testthat::expect_equal(cfb4th:::espn_line(pc["spread"])$spread, -3)
})

test_that("add_4th_probs() keeps the caller's index column", {
  calls <- new.env()
  testthat::local_mocked_bindings(cfbfastr_fourth_down = fake_surface(calls), .package = "cfb4th")

  # get_4th_plays() returns `index`, the play's place in its game
  plays <- dplyr::bind_rows(play, play, play)
  plays$index <- c(57, 12, 90)
  plays$type <- "Rush"
  out <- suppressMessages(cfb4th::add_4th_probs(plays))
  testthat::expect_equal(out$index, c(57, 12, 90))
  testthat::expect_false(".cfb4th_row" %in% names(out))
  testthat::expect_equal(out$go_wp, rep(0.2024, 3))
  # a caller's own .cfb4th_row is the join key, so it is dropped
  plays$.cfb4th_row <- 1
  testthat::expect_false(".cfb4th_row" %in% names(suppressMessages(cfb4th::add_4th_probs(plays))))
  plays$.cfb4th_row <- NULL

  # cfbfastR pbp: only the scorable rows are scored, and the rest keep their index
  plays$type <- NULL
  plays$down[2] <- 3
  out <- suppressMessages(cfb4th::add_4th_probs(plays))
  testthat::expect_equal(out$index, c(57, 12, 90))
  testthat::expect_equal(is.na(out$go_wp), c(FALSE, TRUE, FALSE))

  # and when nothing can be scored
  plays$down <- 3
  testthat::expect_warning(out <- cfb4th::add_4th_probs(plays), "can be scored")
  testthat::expect_equal(out$index, c(57, 12, 90))
})

# two plays of a pre-2014 game as cfbfastR::load_espn_cfb_pbp() returns them
espn_plays <- function() {
  tibble::tibble(
    game_id = 1L, season = 2010L, period = c(1L, 3L), down = 4L, distance = c(5L, 2L),
    pos_team = c("Marshall Thundering Herd", "Ohio State Buckeyes"),
    def_pos_team = c("Ohio State Buckeyes", "Marshall Thundering Herd"),
    start.is_home = c(FALSE, TRUE), homeTeamSpread = 28, gameSpreadAvailable = TRUE,
    # the published flag for the total is NA throughout
    overUnder = 46, overUnderAvailable = NA,
    start.TimeSecsRem = c(1591, 600), start.adj_TimeSecsRem = c(3391, 1500),
    start.yardsToEndzone = c(75L, 33L), pos_score_diff_start = c(-7L, 14L),
    start.pos_team_receives_2H_kickoff = c(TRUE, FALSE),
    start.posTeamTimeouts = c(3L, 2L), start.defPosTeamTimeouts = c(3L, 1L),
    rush = c(FALSE, TRUE), pass = FALSE, type.text = c("Punt", "Rush"),
    # sportsdataverse-py's own decision columns
    go_wp = 0.5, fourth_down_recommendation = "go", go_wp_diff = 0.01
  )
}

test_that("ESPN play-by-play gets the columns cfb4th scores from", {
  out <- cfb4th:::espn_to_cfbfastr(espn_plays())
  # `home` takes pos_team's name format, so pos_team == home is ESPN's start.is_home
  testthat::expect_equal(out$home, rep("Ohio State Buckeyes", 2))
  testthat::expect_equal(out$pos_team == out$home, c(FALSE, TRUE))
  # ESPN's home spread is positive when the home team is favored; CFBD's is negative
  testthat::expect_equal(out$spread, c(-28, -28))
  testthat::expect_equal(out$over_under, c(46, 46))
  testthat::expect_equal(out$TimeSecsRem, c(1591, 600))
  testthat::expect_equal(out$adj_TimeSecsRem, c(3391, 1500))
  testthat::expect_equal(out$yards_to_goal, c(75, 33))
  testthat::expect_equal(out$pos_team_receives_2H_kickoff, c(1, 0))
  testthat::expect_equal(out$pos_team_timeouts_rem_before, c(3, 2))
  testthat::expect_equal(out$def_pos_team_timeouts_rem_before, c(3, 1))
  testthat::expect_equal(out$play_type, c("Punt", "Rush"))
  testthat::expect_true(all(cfb4th:::scoring_cols %in% names(out)))
  # sdv-py's decision columns that add_4th_probs() does not recompute are dropped
  testthat::expect_false(any(c("fourth_down_recommendation", "go_wp_diff") %in% names(out)))

  # no ESPN line: the 2.5 / 55.5 placeholders are not taken as one
  no_line <- espn_plays()
  no_line$gameSpreadAvailable <- c(FALSE, NA)
  no_line$homeTeamSpread <- 2.5
  no_line$overUnder <- 55.5
  out <- cfb4th:::espn_to_cfbfastr(no_line)
  testthat::expect_true(all(is.na(out$spread)))
  testthat::expect_true(all(is.na(out$over_under)))

  no_total <- espn_plays()
  no_total$overUnderAvailable <- FALSE
  out <- cfb4th:::espn_to_cfbfastr(no_total)
  testthat::expect_equal(out$spread, c(-28, -28))
  testthat::expect_true(all(is.na(out$over_under)))

  # a season built without the flags: no spread flag means no line
  no_flags <- dplyr::select(espn_plays(), -"gameSpreadAvailable", -"overUnderAvailable")
  out <- cfb4th:::espn_to_cfbfastr(no_flags)
  testthat::expect_true(all(is.na(out$spread)))
  testthat::expect_true(all(is.na(out$over_under)))

  testthat::expect_equal(nrow(cfb4th:::espn_to_cfbfastr(data.frame())), 0)
})

test_that("load_4th_pbp() loads seasons before 2014 from cfbfastR's ESPN play-by-play", {
  loaded <- character()
  testthat::local_mocked_bindings(
    load_cfb_pbp = function(seasons, ...) {
      loaded <<- c(loaded, paste("cfbd", seasons))
      # the two releases type some shared columns differently
      tibble::tibble(
        game_id = 2L, spread = -3, over_under = 50, rush = 0, pass = 1,
        play_type = "Pass Reception", penalty_text = TRUE
      )
    },
    load_espn_cfb_pbp = function(seasons, ...) {
      loaded <<- c(loaded, paste("espn", seasons))
      dplyr::mutate(espn_plays(), penalty_text = c(NA, "Holding"))
    },
    cfbd_betting_lines = function(year, ...) {
      loaded <<- c(loaded, paste("lines", year))
      tibble::tibble(game_id = 3L, provider = "consensus", spread = "-1", over_under = "40")
    },
    .package = "cfbfastR"
  )
  testthat::local_mocked_bindings(add_4th_probs = function(df, ...) df, .package = "cfb4th")

  # CFBD has no lines before 2013, so it is not asked (and nothing warns);
  # integer seasons pass, and a repeated season loads once
  testthat::expect_no_warning(
    out <- suppressMessages(cfb4th::load_4th_pbp(c(2004L, 2012L, 2013L, 2014L, 2014L)))
  )
  testthat::expect_equal(
    loaded,
    c("espn 2004", "espn 2012", "lines 2013", "lines 2013", "espn 2013",
      "lines 2014", "lines 2014", "cfbd 2014")
  )
  testthat::expect_equal(nrow(out), 7)
  # with no CFBD line for the game, ESPN's line (CFBD convention) is the one used
  testthat::expect_equal(out$spread, c(rep(-28, 6), -3))
  testthat::expect_true(all(is.na(out$provider)))
  testthat::expect_equal(out$go, c(rep(c(0, 100), 3), 100))
  testthat::expect_equal(out$penalty_text, c(rep(c(NA, "Holding"), 3), "TRUE"))
})

test_that("load_4th_pbp() refuses seasons outside 2004 to this year", {
  for (bad in list(2003, c(2010, NA), "2010", 2010.5, Inf, cfb4th:::default_season() + 1)) {
    testthat::expect_error(cfb4th::load_4th_pbp(bad), "whole-number seasons from 2004")
  }
})
