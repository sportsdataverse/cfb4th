# Rebuild R/sysdata.rda.
#
# Since cfb4th 0.3.0 the models are cfbfastR's shared models (the
# `cfb_model_artifacts` release of sportsdataverse-data), downloaded and cached
# by cfbfastR, so the legacy ep_model (nnet::multinom), fg_model (mgcv::bam)
# and punt_df that used to ship here are gone. Only team_info, carried over
# from the earlier sysdata, remains.

old <- new.env()
load("R/sysdata.rda", envir = old)
team_info <- old$team_info

usethis::use_data(team_info, internal = TRUE, overwrite = TRUE)
