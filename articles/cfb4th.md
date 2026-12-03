# Get Started with cfb4th

First load the packages and some data.
[`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
loads `cfbfastR` data and computes 4th down probabilities (depending on
your computer, this may take up to a minute or two per season).

``` r

library(cfb4th)
library(dplyr)
library(knitr)
library(tibble)
library(gt)
```

### Easy mode: using cfbfastR data

Here’s what the data obtained using
[`load_4th_pbp()`](https://cfb4th.sportsdataverse.org/reference/load_4th_pbp.md)
looks like:

``` r

suppressWarnings(
  data <- cfb4th::load_4th_pbp(2020) %>% 
    dplyr::filter(.data$week %in% 1:14)
)
data %>%
  dplyr::filter(!is.na(go_boost)) %>%
  utils::head(10) %>%
  dplyr::select(
    pos_team, distance, yards_to_goal, go_boost, first_down_prob, 
    wp_fail, wp_succeed, go_wp, fg_make_prob, miss_fg_wp, make_fg_wp, 
    fg_wp, punt_wp
  ) %>%
  knitr::kable(digits = 2)
```

Or we can add some filters to look up a certain game:

``` r

data %>%
  dplyr::filter(week == 12, pos_team == "Utah", down == 4) %>%
  dplyr::select(
    pos_team, distance, yards_to_goal, go_boost, first_down_prob, 
    wp_fail, wp_succeed, go_wp, fg_make_prob, miss_fg_wp, make_fg_wp, 
    fg_wp, punt_wp
  ) %>%
  knitr::kable(digits = 2)
```

### Calculations from user input

The below shows the bare minimum amount of information that has to be
fed to `cfb4th` in order to compute 4th down decision recommendations.
The main function on user-input data is
[`add_4th_probs()`](https://cfb4th.sportsdataverse.org/reference/add_4th_probs.md).

Teams are included to help the model easily track the simulations. The
`season` sets the rule era the fourth-down and field-goal models read,
and `spread` is the home team’s line, negative when the home team is
favoured.

``` r

one_play <-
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
one_play %>%
  cfb4th::add_4th_probs() %>%
  dplyr::select(
    pos_team, distance, yards_to_goal, go_boost, first_down_prob, 
    wp_fail, wp_succeed, go_wp, fg_make_prob, miss_fg_wp, make_fg_wp, 
    fg_wp, punt_wp
  ) %>%
  knitr::kable(digits = 2)
#> Computing probabilities for 1 plays. . .
```

| pos_team | distance | yards_to_goal | go_boost | first_down_prob | wp_fail | wp_succeed | go_wp | fg_make_prob | miss_fg_wp | make_fg_wp | fg_wp | punt_wp |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Utah | 4 | 40 | 0.58 | 0.52 | 0.81 | 0.93 | 0.87 | 0.39 | 0.81 | 0.91 | 0.85 | 0.87 |

### Make a summary table

Let’s put the play above into a table using the provided function
[`make_table_data()`](https://cfb4th.sportsdataverse.org/reference/make_table_data.md),
which makes it easier to interpret the recommendations for a play. This
function only works with one play at a time since it makes a table using
the results from the play.

``` r

one_table <- one_play %>%
  cfb4th::add_4th_probs() %>%
  cfb4th::make_table_data()
#> Computing probabilities for 1 plays. . .
one_table %>%
  knitr::kable(digits = 1)
```

| choice             | choice_prob | success_prob | fail_wp | success_wp |
|:-------------------|------------:|-------------:|--------:|-----------:|
| Go for it          |        87.4 |         52.0 |    81.3 |       93.1 |
| Punt               |        86.9 |           NA |      NA |         NA |
| Field goal attempt |        84.9 |         38.7 |    81.2 |       90.6 |

``` r

# the sentence below quotes two of these; stop rather than print "NA%" if the
# play could not be scored (the models are downloaded on first use)
choice_wp <- function(choice) {
  wp <- one_table$choice_prob[one_table$choice == choice]
  if (length(wp) != 1 || is.na(wp)) {
    stop("The example play could not be scored; check the network connection.")
  }
  round(wp, 1)
}
```

Looking at the table, the offense would be expected to have 87.4% win
probability if they had gone for it and 86.9% if they punted.

### Getting 4th down plays from a live game

`cfbfastR` isn’t available for live games and typing all the plays in by
hand is annoying. So how does the 4th down bot work? With thanks to the
ESPN API, which can be accessed using
[`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md).

[`get_4th_plays()`](https://cfb4th.sportsdataverse.org/reference/get_4th_plays.md)
takes one row identifying the game: its ESPN game id and the home and
away teams (a row of
[`cfbfastR::cfbd_game_info()`](https://cfbfastR.sportsdataverse.org/reference/cfbd_game_info.html)
works too, given a CFBD API key).

``` r

# Utah at USC, 2019 week 4
game <- data.frame(game_id = 401114220, home_team = "USC", away_team = "Utah", week = 4)
plays <- cfb4th::get_4th_plays(game) %>%
  tail(1)
plays %>% 
  dplyr::select("desc", "TimeSecsRem")
#> # A tibble: 1 × 2
#>   desc                        TimeSecsRem
#>   <chr>                             <dbl>
#> 1 Jadon Redding 38 yd FG GOOD         241
plays %>% 
  cfb4th::add_4th_probs() %>%
  cfb4th::make_table_data() %>%
  knitr::kable(digits = 1)
#> Computing probabilities for 1 plays. . .
```

| choice             | choice_prob | success_prob | fail_wp | success_wp |
|:-------------------|------------:|-------------:|--------:|-----------:|
| Go for it          |         6.0 |         27.1 |     2.4 |       15.7 |
| Field goal attempt |         4.4 |         70.2 |     2.4 |        5.2 |
| Punt               |          NA |           NA |      NA |         NA |

## **Our Authors**

- [Jared Lee](https://x.com/JaredDLee)
  [![@JaredDLee](https://img.shields.io/twitter/follow/JaredDLee?color=blue&label=%40JaredDLee&logo=x&style=for-the-badge)](https://x.com/JaredDLee)
  [![@Kazink36](https://img.shields.io/github/followers/Kazink36?color=eee&logo=Github&style=for-the-badge)](https://github.com/Kazink36)
- [Ben Baldwin](https://x.com/benbbaldwin)
  [![@benbbaldwin](https://img.shields.io/twitter/follow/benbbaldwin?color=blue&label=%40benbbaldwin&logo=x&style=for-the-badge)](https://x.com/benbbaldwin)
  [![@guga31bb](https://img.shields.io/github/followers/guga31bb?color=eee&logo=Github&style=for-the-badge)](https://github.com/guga31bb)
- [Saiem Gilani](https://x.com/saiemgilani)
  [![@saiemgilani](https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge)](https://x.com/saiemgilani)
  [![@saiemgilani](https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge)](https://github.com/saiemgilani)

### **Our Contributors**

- [Sebastian Carl](https://x.com/mrcaseb)
  [![@mrcaseb](https://img.shields.io/twitter/follow/mrcaseb?color=blue&label=%40mrcaseb&logo=x&style=for-the-badge)](https://x.com/mrcaseb)
  [![@mrcaseb](https://img.shields.io/github/followers/mrcaseb?color=eee&logo=Github&style=for-the-badge)](https://github.com/mrcaseb)

### **Citation**

To cite the [**`cfb4th`**](https://cfb4th.sportsdataverse.org/) R
package in publications, use:

BibTeX Citation

``` bibtex
@misc{cfb4th,
  author = {Jared Lee and Ben Baldwin and Saiem Gilani},
  title = {cfb4th: The SportsDataverse},
  url = {https://cfb4th.sportsdataverse.org/},
  year = {2026}
}
```

### **Related SportsDataverse packages**

- [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) - college
  football
- [**hoopR**](https://hoopR.sportsdataverse.org/) - men’s basketball
- [**wehoop**](https://wehoop.sportsdataverse.org/) - women’s basketball
- [**baseballr**](https://baseballr.sportsdataverse.org/) - baseball
- [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) - hockey
- [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) - betting odds
- [**sportyR**](https://sportyR.sportsdataverse.org/) - playing surfaces
- [**sportsdataverse-py**](https://py.sportsdataverse.org/) - the Python
  package
- [**sportsdataverse-R**](https://r.sportsdataverse.org/) - the R
  meta-package
