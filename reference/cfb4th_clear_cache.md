# Reset the model cache

The fourth-down, win-probability, expected-points and field-goal models,
and the punt distribution, are the shared SportsDataverse models that
'cfbfastR' downloads from the `cfb_model_artifacts` release of
sportsdataverse-data the first time they are needed and caches under
`tools::R_user_dir("cfbfastR", "cache")`. `cfb4th_clear_cache()` clears
that cache with
[`cfbfastR::cfb_clear_model_cache()`](https://cfbfastR.sportsdataverse.org/reference/cfb_clear_model_cache.html),
and also removes the folder `tools::R_user_dir("cfb4th", "cache")` where
cfb4th 0.2.0 and earlier kept their own models. Clear the cache to force
a fresh download, for example after a model update.

A cleared cache leaves nothing to fall back on offline, so clear it only
with a working connection.

## Usage

``` r
cfb4th_clear_cache(type = c("all", "fd_model", "wp_model"))
```

## Arguments

- type:

  Deprecated and ignored. The models used to be cached one by one
  (`"fd_model"`, `"wp_model"`); they are now cleared together, whatever
  `type` is. Any value other than `"all"` warns.

## Value

Returns `TRUE` invisibly once the cache has been cleared.

## Examples

``` r
# point the cache at a temporary folder, so the example leaves your cached
# models alone (it still drops the models loaded in this session)
old <- Sys.getenv("R_USER_CACHE_DIR", unset = NA)
Sys.setenv(R_USER_CACHE_DIR = tempfile())
cfb4th_clear_cache()
if (is.na(old)) Sys.unsetenv("R_USER_CACHE_DIR") else Sys.setenv(R_USER_CACHE_DIR = old)
```
