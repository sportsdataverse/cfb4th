# Preparing plays for scoring. The scoring itself is cfbfastR's, see
# R/decision_functions.R.

# The season scored when a play has none. The fourth-down and field-goal models
# read the season only through its rule era, and every season after 2020 is the
# last era, so the current year scores a game of today's rules.
default_season <- function() {
  as.integer(format(Sys.Date(), "%Y"))
}

# data prep function
prepare_df <- function(df) {
  season <- if ("season" %in% names(df)) {
    suppressWarnings(as.numeric(as.character(df$season)))
  } else {
    rep(NA_real_, nrow(df))
  }
  if (anyNA(season)) {
    fill <- default_season()
    cli::cli_warn(c(
      "{sum(is.na(season))} play{?s} ha{?s/ve} no {.field season}, so {?it is/they are} scored as a {fill} game.",
      "i" = "The fourth-down and field-goal models read the season's rule era (cuts after 2006, 2013 and 2020); add a {.field season} column to score an earlier season."
    ))
    season[is.na(season)] <- fill
  }
  df$season <- season

  df %>%
    dplyr::mutate(
      down = 4,
      # set timeouts to default if data says it's negative. May not be accurate
      # but fewer timeouts could give drastically different results in end of
      # game situations
      pos_team_timeouts_rem_before = as.double(.data$pos_team_timeouts_rem_before),
      def_pos_team_timeouts_rem_before = as.double(.data$def_pos_team_timeouts_rem_before),
      pos_team_timeouts_rem_before = dplyr::if_else(
        .data$pos_team_timeouts_rem_before < 0,
        3,
        .data$pos_team_timeouts_rem_before
      ),
      def_pos_team_timeouts_rem_before = dplyr::if_else(
        .data$def_pos_team_timeouts_rem_before < 0,
        3,
        .data$def_pos_team_timeouts_rem_before
      )
    )
}

# #########################################################################################
# other: this isn't used by the bot or shiny app but helps get an cfbfastR df read

# prepare raw pbp data
prepare_cfbfastr_data <- function(pbp) {

  # some prep
  data <- pbp %>%
    dplyr::mutate(
      qtr = .data$period
      #type = ifelse(tolower(season_type) == "reg", "reg", "post")
    ) %>%
    dplyr::filter(
      .data$adj_TimeSecsRem > 30,
      !is.na(.data$TimeSecsRem),
      !is.na(.data$period),
      !is.na(.data$pos_team),
      !is.na(.data$spread),
      .data$yards_to_goal > 0,
      .data$period <= 4
    )

  return(data)

}
