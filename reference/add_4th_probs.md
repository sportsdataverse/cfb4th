# Get 4th down decision probabilities

Get various probabilities associated with each option on 4th downs (go
for it, kick field goal, punt).

## Usage

``` r
add_4th_probs(df)
```

## Arguments

- df:

  A data frame of decisions to be computed for.

## Value

The input data frame with the following columns added (any existing
columns of these names are replaced):

- go_boost:

  Gain (or loss) in win prob associated with choosing to go for it
  (percentage points).

- first_down_prob:

  Probability of earning a first down if going for it on 4th down.

- wp_fail:

  Win probability in the event of a failed 4th down attempt.

- wp_succeed:

  Win probability in the event of a successful 4th down attempt.

- go_wp:

  Average win probability when going for it on 4th down.

- fg_make_prob:

  Probability of making field goal.

- miss_fg_wp:

  Win probability in the event of a missed field goal.

- make_fg_wp:

  Win probability in the event of a made field goal.

- fg_wp:

  Average win probability when attempting field goal.

- punt_wp:

  Average win probability when punting.

If no play can be scored (a 4th down in regulation with more than 30
seconds left, a `spread`, a `pos_team` and `yards_to_goal` \> 0), the
input is returned with these columns `NA`, with a warning unless it has
no rows.

## Details

Each option is scored as a win probability with the shared
SportsDataverse models – the fourth-down yards-gained model and the
expected-points, win-probability and field-goal models of the
`cfb_model_artifacts` release of sportsdataverse-data, and its punt
end-yardline distribution – by the fourth-down surface of 'cfbfastR', so
a play gets the same numbers here as in 'cfbfastR' play-by-play. The
models are downloaded the first time they are needed and cached by
'cfbfastR'; see
[`cfb4th_clear_cache()`](https://cfb4th.sportsdataverse.org/reference/cfb4th_clear_cache.md).

`df` needs the columns `home`, `pos_team`, `spread`, `over_under`,
`period`, `TimeSecsRem`, `adj_TimeSecsRem`, `down`, `distance`,
`yards_to_goal`, `pos_score_diff_start`, `pos_team_receives_2H_kickoff`,
`pos_team_timeouts_rem_before` and `def_pos_team_timeouts_rem_before`,
and should have `season`.

- `pos_team_receives_2H_kickoff` is `1` when the team with the ball
  receives the second-half kickoff and `0` otherwise
  ([`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
  builds it). 'cfbfastR' reads it for first-half plays and leaves the
  decision columns `NA` without it.

- `spread` is the home team's line in the CFBD convention: negative when
  the home team is favoured (`-7` is the home team giving seven points).
  `over_under` is the game total.

- `season` sets the rule era the fourth-down and field-goal models read
  (seasons through 2006, 2007-2013, 2014-2020, and 2021 on). A play
  without one is scored as a current-season game, with a warning.

- Without a `type` column, `df` is taken to be 'cfbfastR' play-by-play
  and only the 4th downs in regulation with more than 30 seconds left, a
  `spread`, a `pos_team` and `yards_to_goal` \> 0 are scored. With one
  (as from
  [`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)),
  every row is scored as a 4th down.

A play is left `NA` where 'cfbfastR' does not score it: with 30 seconds
or fewer left in the game (`adj_TimeSecsRem`), at `yards_to_goal` 0 or
100, or without a pre-game line. `punt_wp` is `NA` inside the opponent's
31, where the punt distribution has no data, and `go_boost` then
compares going for it with the field goal. A warning says so if nothing
could be scored, or if `punt_wp` is missing where the punt distribution
applies (both usually a failed model download).

## Examples

``` r
# \donttest{
 play <-
  tibble::tibble(
    # Game Info
    season = 2024,
    home = "Utah",
    away = "BYU",
    pos_team = "Utah",
    def_pos_team = "BYU",
    spread = -7,
    over_under = 55,

    # Situation Info
    half = 2,
    period = 3, # Quarter
    TimeSecsRem = 900, # Half Seconds Remaining
    adj_TimeSecsRem = 900, # Game Seconds Remaining
    down = 4,
    distance = 4,
    yards_to_goal = 40,
    pos_score_diff_start = 7,

    pos_team_receives_2H_kickoff = 1,
    pos_team_timeouts_rem_before = 3,
    def_pos_team_timeouts_rem_before = 3

  )

 # the models are downloaded the first time they are needed; try() keeps
 # the example from failing without network
 try(cfb4th::add_4th_probs(play))
#> Computing probabilities for 1 plays. . .
#> # A tibble: 1 × 28
#>   season home  away  pos_team def_pos_team spread over_under  half period
#>    <dbl> <chr> <chr> <chr>    <chr>         <dbl>      <dbl> <dbl>  <dbl>
#> 1   2024 Utah  BYU   Utah     BYU              -7         55     2      3
#> # ℹ 19 more variables: TimeSecsRem <dbl>, adj_TimeSecsRem <dbl>, down <dbl>,
#> #   distance <dbl>, yards_to_goal <dbl>, pos_score_diff_start <dbl>,
#> #   pos_team_receives_2H_kickoff <dbl>, pos_team_timeouts_rem_before <dbl>,
#> #   def_pos_team_timeouts_rem_before <dbl>, go_boost <dbl>,
#> #   first_down_prob <dbl>, wp_fail <dbl>, wp_succeed <dbl>, go_wp <dbl>,
#> #   fg_make_prob <dbl>, miss_fg_wp <dbl>, make_fg_wp <dbl>, fg_wp <dbl>,
#> #   punt_wp <dbl>

# }
```
