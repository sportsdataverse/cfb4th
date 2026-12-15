# Parity with cfbfastR on real plays.
#
# fixtures/sdvpy_cfb4th_2023_slice_inputs.csv: 302 real 2023 fourth downs, the
# inputs of sportsdataverse-py's cfb4th oracle slice
# (tests/cfb/fixtures/cfb4th_2023_slice.csv on sdv-py main, 2026-12-02; see that
# directory's README for how the plays were drawn from the 2023 play-by-play).
# Converted to cfb4th's input columns:
#   * `spread` = -homeTeamSpread (cfb4th and cfbfastR take the CFBD home line,
#     negative when the home team is favored; ESPN's homeTeamSpread is the
#     opposite), `over_under` = overUnder;
#   * `home` / `away` / `pos_team` are labels built from game_id and
#     start.is_home, which is all the models read of the teams;
#   * `sdvpy_pos_team_spread` keeps sdv-py's start.pos_team_spread, to check the
#     spread conversion against.
# The slice's own cfb4th_* columns (cfb4th 0.1.2 outputs) are not carried over.

slice_plays <- function() {
  utils::read.csv(
    test_path("fixtures", "sdvpy_cfb4th_2023_slice_inputs.csv"),
    colClasses = c(id = "character", game_id = "character")
  )
}

test_that("the fixture's spread converts to sdv-py's possession-team spread", {
  plays <- slice_plays()
  expect_equal(nrow(plays), 302)
  expect_true(all(plays$down == 4))
  # the possession team's spread, positive when the offense is favored, is the
  # negated CFBD home line for the home team and the line itself for the away
  # team; cfbfastR's own conversion is pinned through first_down_prob below
  expect_equal(
    ifelse(plays$pos_team == plays$home, -plays$spread, plays$spread),
    plays$sdvpy_pos_team_spread
  )
})

test_that("add_4th_probs() matches cfbfastR's fourth-down surface on real plays", {
  skip_on_cran()
  skip_if_offline()

  plays <- slice_plays()
  ours <- suppressMessages(cfb4th::add_4th_probs(plays))
  # cfbfastR's exported surface, given the same plays: this pins cfb4th's own
  # glue (preparation, the season split and the column renames)
  theirs <- cfbfastR::cfb_fourth_down_decisions(plays, season = 2023)
  theirs$fg_make_prob <- theirs$fourth_down_fg_make_prob

  # the scorable plays: 293 of the 302 (the rest are at yards_to_goal 0 or in
  # the last 30 seconds of the game)
  expect_equal(sum(!is.na(ours$go_wp)), 293)
  for (col in cfb4th:::prob_cols) {
    expect_identical(is.na(ours[[col]]), is.na(theirs[[col]]), label = col)
    expect_equal(ours[[col]], theirs[[col]], tolerance = 1e-12, label = col)
  }
})

test_that("first_down_prob matches cfbfastR's exported fourth-down calculator", {
  skip_on_cran()
  skip_if_offline()

  plays <- slice_plays()
  ours <- suppressMessages(cfb4th::add_4th_probs(plays))
  # calculate_fourth_down() takes the model's own inputs, built here from the
  # fixture independently of cfb4th: the possession team's spread (positive
  # when favored) and its implied total
  home <- plays$pos_team == plays$home
  home_line <- -plays$spread
  calc <- cfbfastR::calculate_fourth_down(
    data.frame(
      down = 4,
      distance = plays$distance,
      yards_to_goal = plays$yards_to_goal,
      posteam_total = ifelse(
        home, (home_line + plays$over_under) / 2, (plays$over_under - home_line) / 2
      ),
      posteam_spread = plays$sdvpy_pos_team_spread
    ),
    season = 2023
  )
  scored <- !is.na(ours$first_down_prob)
  expect_equal(
    ours$first_down_prob[scored], calc$fd_conversion_prob[scored],
    tolerance = 1e-12
  )
})
