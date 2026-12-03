
<!-- README.md is generated from README.Rmd. Please edit that file -->

# **cfb4th** <a href='https://cfb4th.sportsdataverse.org'><img alt="cfb4th hex logo" src='https://raw.githubusercontent.com/sportsdataverse/cfb4th/main/man/figures/logo.png' align="right" width="25%" min-width="120px" /></a>

<!-- badges: start -->

[![R-universe](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=r-universe&prefix=v&query=%24.Version&url=https%3A%2F%2Fsportsdataverse.r-universe.dev%2Fapi%2Fpackages%2Fcfb4th)](https://sportsdataverse.r-universe.dev/cfb4th)
[![Version-Number](https://img.shields.io/github/r-package/v/sportsdataverse/cfb4th?label=cfb4th&logo=R&style=for-the-badge)](https://github.com/sportsdataverse/cfb4th/)
[![R-CMD-check](https://img.shields.io/github/actions/workflow/status/sportsdataverse/cfb4th/R-CMD-check.yaml?branch=main&label=R-CMD-Check&logo=R&logoColor=white&style=for-the-badge)](https://github.com/sportsdataverse/cfb4th/actions/workflows/R-CMD-check.yaml)
[![Codecov](https://img.shields.io/codecov/c/github/sportsdataverse/cfb4th?logo=codecov&style=for-the-badge)](https://app.codecov.io/gh/sportsdataverse/cfb4th)
[![pkgdown](https://img.shields.io/github/actions/workflow/status/sportsdataverse/cfb4th/pkgdown.yaml?branch=main&label=pkgdown&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/cfb4th/actions/workflows/pkgdown.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg?style=for-the-badge&logo=github)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg?style=for-the-badge)](https://github.com/sportsdataverse/cfb4th/blob/main/LICENSE.md)
[![Contributors](https://img.shields.io/github/contributors/sportsdataverse/cfb4th?style=for-the-badge)](https://github.com/sportsdataverse/cfb4th/graphs/contributors)
[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/cfb4th?style=for-the-badge&logo=github)](https://github.com/sportsdataverse/cfb4th)
[![X Follow](https://img.shields.io/twitter/follow/aisports_4th?color=blue&label=%40aisports_4th&logo=x&style=for-the-badge)](https://x.com/aisports_4th)
[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

<!-- badges: end -->

This is the package that powers the [A.I. Sports College Football 4th
Down Model](https://kazink.shinyapps.io/cfb_fourth_down/) discussed in
[this UteZone
article.](https://247sports.com/college/utah/LongFormArticle/Utah-Fourth-Downs-2020-159851937/)
The model is heavily based on the work and
[code](https://www.nfl4th.com/) produced by [Ben
Baldwin](https://x.com/benbbaldwin) for his [4th Down Calculator
for the NFL](https://rbsdm.com/stats/fourth_calculator/)

Data freshness and pipeline status for every SportsDataverse dataset:
[sportsdataverse.org/status](https://sportsdataverse.org/status).

## **Installation**

You can install the latest build from [R-universe](https://sportsdataverse.r-universe.dev/cfb4th) with:

```r
install.packages("cfb4th", repos = c("https://sportsdataverse.r-universe.dev", getOption("repos")))
```

You can install the development version of [**`cfb4th`**](https://github.com/sportsdataverse/cfb4th/) from GitHub with:

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("sportsdataverse/cfb4th")
# or, with remotes:
# if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
# remotes::install_github("sportsdataverse/cfb4th")
```

The models are the shared SportsDataverse college-football models, the
same ones `cfbfastR` and sportsdataverse-py score: `add_4th_probs()`
runs the fourth-down decision surface of
[**`cfbfastR`**](https://cfbfastR.sportsdataverse.org/), which
downloads the models from the
[`cfb_model_artifacts`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/cfb_model_artifacts)
release of sportsdataverse-data the first time they are needed and
caches them, so the first call to `add_4th_probs()` needs network
access. Clear the cache to force a fresh download with
`cfb4th_clear_cache()`.

## **Quick start**

```r
library(cfb4th)

# a season of cfbfastR play-by-play with the fourth-down decision columns added
pbp <- load_4th_pbp(2020)

# the last fourth down of one game from ESPN, scored and laid out as a decision table
game <- data.frame(game_id = 401114223, home_team = "BYU", away_team = "Utah", week = 1)
plays <- get_4th_plays(game)
make_table_data(add_4th_probs(utils::tail(plays, 1)))
```

The [Get Started article](https://cfb4th.sportsdataverse.org/articles/cfb4th.html) walks through both workflows.

## **Features**

  - **Go for it** scores the fourth-down model's distribution of yards
    gained (from a ten-yard loss to a 65-yard gain, given the down,
    distance, field position, the offense's spread and implied total,
    and the season's rule era): the game state after every outcome -- a
    first down, a touchdown or a turnover on downs -- is scored for win
    probability, and the results are weighted by each outcome's
    probability
  - **Punt** averages the win probability over an empirical
    distribution of where punts from that spot end up, return
    touchdowns included
  - **Field goal** blends the win probabilities after a make and after
    a miss by the field-goal model's make probability for the distance
    and era, which is zero beyond a 59-yard try and shaded down from
    about 52 yards

## **Current limitations**

There are some edge cases that are not accounted for. These should only
make a marginal difference to the recommendations as they are largely
edge cases (e.g. the possibility for a field goal to be blocked and
returned).

  - **Go for it** does not allow for a turnover return. Long returns
    are extremely rare: in 2018 and 2019 in the NFL there were only
    four defensive touchdowns on plays where teams went for fourth
    downs out of 1,236 plays, and all of these happened when the game
    was well in hand for the other team. A touchdown counts six points
    before the kickoff; the extra point or two-point try is not modeled
  - **Punt** doesn't account for the punter or returner and ignores
    penalties on returns, and it is not scored inside the opponent's
    31, where the punt distribution has no data
  - **Field goal** doesn't account for who the kicker is, what the
    weather is (only relevant for outdoor games), or the possibility of
    a kick being blocked and returned for a touchdown

## **Get Started**

To get started with cfb4th please see [this
article](https://cfb4th.sportsdataverse.org/articles/cfb4th.html).

  - [The logic of the shiny
    app](https://github.com/Kazink36/cfb_fourth_down/blob/main/app.R)

  - [The code that powers the
    bot](https://github.com/Kazink36/cfb_fourth_down/tree/main/bot)

  - [The bot can be found on X
    here.](https://x.com/aisports_4th)

## **Documentation**

- [Package site](https://cfb4th.sportsdataverse.org/)
- [Function reference](https://cfb4th.sportsdataverse.org/reference/index.html)
- Articles:
  - [Get Started with cfb4th](https://cfb4th.sportsdataverse.org/articles/cfb4th.html)
- [NEWS / changelog](https://cfb4th.sportsdataverse.org/news/index.html)

## **Companion packages**

* [**`cfbfastR`**](https://cfbfastR.sportsdataverse.org/) — the college football play-by-play `load_4th_pbp()` reads, and the fourth-down decision surface `add_4th_probs()` runs.
* [**`cfbseedR`**](https://cfbseedR.sportsdataverse.org/) — simulate college football seasons, conference standings and the College Football Playoff.
* [**`cfbplotR`**](https://cfbplotR.sportsdataverse.org/) and [**`sdvplotR`**](https://sdvplotR.sportsdataverse.org/) — team logos, colors and `gt` tables for plotting decisions.

## **The SportsDataverse**

[**`cfb4th`**](https://cfb4th.sportsdataverse.org/) is part of the [SportsDataverse](https://sportsdataverse.org/), a set of
open-source packages for sports data.

| Package | Sport / Scope |
|---|---|
| [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) | College football |
| [**hoopR**](https://hoopR.sportsdataverse.org/) | Men's basketball (NBA and NCAA) |
| [**wehoop**](https://wehoop.sportsdataverse.org/) | Women's basketball (WNBA and NCAA) |
| [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) | Hockey (NHL and PWHL) |
| [**baseballr**](https://billpetti.github.io/baseballr/) | Baseball (MLB, MiLB, NCAA) |
| [**softballR**](https://github.com/sportsdataverse/softballR) | College softball |
| [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) | Sports betting odds |
| [**recruitR**](https://recruitR.sportsdataverse.org/) | College football recruiting |
| [**usfootballR**](https://usfootballR.sportsdataverse.org/) | US soccer |
| [**cfbseedR**](https://cfbseedR.sportsdataverse.org/) · [**cfb4th**](https://cfb4th.sportsdataverse.org/) | CFB playoff simulation · fourth-down decisions |
| [**cfbplotR**](https://cfbplotR.sportsdataverse.org/) · [**sdvplotR**](https://sdvplotR.sportsdataverse.org/) · [**sportyR**](https://sportyR.sportsdataverse.org/) | Logos, colors, tables · playing surfaces |
| [**sportsdataverse-R**](https://r.sportsdataverse.org/) | Umbrella R metapackage |
| [**sportsdataverse-py**](https://py.sportsdataverse.org/) · [**sportsdataverse.js**](https://js.sportsdataverse.org/) | Python and Node.js |

See the full ecosystem at [sportsdataverse.org](https://sportsdataverse.org/).

## **Follow the SportsDataverse (@SportsDataverse) on X and star this repo**

[![X
Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

[![GitHub
stars](https://img.shields.io/github/stars/sportsdataverse/cfb4th.svg?color=eee&logo=github&style=for-the-badge&label=Star%20cfb4th&maxAge=2592000)](https://github.com/sportsdataverse/cfb4th)

<a href="https://github.com/sportsdataverse/cfb4th"> <picture>
<source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/sportsdataverse/cfb4th/star-history/star-history-dark.svg">
<img alt="Star history of sportsdataverse/cfb4th" src="https://raw.githubusercontent.com/sportsdataverse/cfb4th/star-history/star-history.png" width="600">
</picture> </a>

## **Our Authors**

  - [Jared Lee](https://github.com/Kazink36) </br>
    <a href="https://github.com/Kazink36" target="blank"><img src="https://img.shields.io/github/followers/Kazink36?color=eee&logo=Github&style=for-the-badge" alt="@Kazink36" /></a>

  - [Sebastian Carl](https://x.com/mrcaseb)  
    <a href="https://x.com/mrcaseb" target="blank"><img src="https://img.shields.io/twitter/follow/mrcaseb?color=blue&label=%40mrcaseb&logo=x&style=for-the-badge" alt="@mrcaseb" /></a>
    <a href="https://github.com/mrcaseb" target="blank"><img src="https://img.shields.io/github/followers/mrcaseb?color=eee&logo=Github&style=for-the-badge" alt="@mrcaseb" /></a>

  - [Ben Baldwin](https://x.com/benbbaldwin)  
    <a href="https://x.com/benbbaldwin" target="blank"><img src="https://img.shields.io/twitter/follow/benbbaldwin?color=blue&label=%40benbbaldwin&logo=x&style=for-the-badge" alt="@benbbaldwin" /></a>
    <a href="https://github.com/guga31bb" target="blank"><img src="https://img.shields.io/github/followers/guga31bb?color=eee&logo=Github&style=for-the-badge" alt="@guga31bb" /></a>

-   [Saiem Gilani](https://x.com/saiemgilani)
<a href="https://x.com/saiemgilani" target="blank"><img src="https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge" alt="@saiemgilani" /></a>
<a href="https://github.com/saiemgilani" target="blank"><img src="https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge" alt="@saiemgilani" /></a>

<!-- cheatsheet-section -->

## **Cheat sheet**

A printable two-page reference for **`cfb4th`**, shared with **`sdvplotR`** and **`cfbseedR`**.

📄 **[Download the sdvplotR / cfb4th / cfbseedR cheat sheet (PDF)](https://sportsdataverse.org/cheatsheets/sdvplotR-cfb4th-cfbseedR.pdf)**

Free to download, print and hand out; light and dark, US Letter landscape.
Every SportsDataverse package has one — browse them all at
**[sportsdataverse.org/cheatsheets](https://sportsdataverse.org/cheatsheets)**.

## **Citations**

To cite the [**`cfb4th`**](https://cfb4th.sportsdataverse.org/) R
package in publications, use:

BibTeX Citation

``` bibtex
@misc{lee_et_al_2021_cfb4th,
  author = {Jared Lee and Ben Baldwin and Sebastian Carl and Saiem Gilani},
  title = {cfb4th: The SportsDataverse's R Package for College Football 4th Down Modeling.},
  url = {https://cfb4th.sportsdataverse.org/},
  year = {2026}
}
```

## **License**

[**`cfb4th`**](https://cfb4th.sportsdataverse.org/) is released under the [MIT License](https://github.com/sportsdataverse/cfb4th/blob/main/LICENSE.md).
