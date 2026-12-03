# The model cache.
#
# cfb4th no longer downloads models of its own: the fourth-down surface is
# cfbfastR's (R/decision_functions.R), and cfbfastR downloads the shared models
# from the `cfb_model_artifacts` release of sportsdataverse-data and caches them
# under tools::R_user_dir("cfbfastR", "cache") (in tempdir() under R CMD
# check), refreshing a cached copy once it is a day old.
#
# cfb4th <= 0.2.0 downloaded fd_model.rds and wp_model.rds from this
# repository's `model_archive` release and cached them under
# tools::R_user_dir("cfb4th", "cache"). Nothing reads that folder any more;
# cfb4th_clear_cache() removes it.

cfb4th_cache_root <- function() {
  tools::R_user_dir("cfb4th", "cache")
}

#' Reset the model cache
#'
#' @description
#' The fourth-down, win-probability, expected-points and field-goal models, and
#' the punt distribution, are the shared SportsDataverse models that
#' 'cfbfastR' downloads from the `cfb_model_artifacts` release of
#' sportsdataverse-data the first time they are needed and caches under
#' `tools::R_user_dir("cfbfastR", "cache")`. `cfb4th_clear_cache()` clears that
#' cache with [cfbfastR::cfb_clear_model_cache()], and also removes the folder
#' `tools::R_user_dir("cfb4th", "cache")` where cfb4th 0.2.0 and earlier kept
#' their own models. Clear the cache to force a fresh download, for example
#' after a model update.
#'
#' A cleared cache leaves nothing to fall back on offline, so clear it only with
#' a working connection.
#'
#' @param type Deprecated and ignored. The models used to be cached one by one
#'   (`"fd_model"`, `"wp_model"`); they are now cleared together, whatever
#'   `type` is. Any value other than `"all"` warns.
#'
#' @return Returns `TRUE` invisibly once the cache has been cleared.
#' @export
#'
#' @examples
#' # point the cache at a temporary folder, so the example leaves your cached
#' # models alone (it still drops the models loaded in this session)
#' old <- Sys.getenv("R_USER_CACHE_DIR", unset = NA)
#' Sys.setenv(R_USER_CACHE_DIR = tempfile())
#' cfb4th_clear_cache()
#' if (is.na(old)) Sys.unsetenv("R_USER_CACHE_DIR") else Sys.setenv(R_USER_CACHE_DIR = old)
cfb4th_clear_cache <- function(type = c("all", "fd_model", "wp_model")) {
  type <- match.arg(type)
  if (type != "all") {
    cli::cli_warn(c(
      "The {.arg type} argument of {.fn cfb4th_clear_cache} is deprecated as of cfb4th 0.3.0 and is ignored.",
      "i" = "The models are now {.pkg cfbfastR}'s shared models, cached and cleared together."
    ))
  }
  unlink(cfb4th_cache_root(), recursive = TRUE)
  cfbfastR::cfb_clear_model_cache()
  invisible(TRUE)
}
