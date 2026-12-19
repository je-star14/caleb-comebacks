# Reads config.yml from the project root and sets the constants the scripts use.
# Sourced by R/analysis_helpers.R, R/01_build.R, R/fetch_data.R and R/run_all.R.

CFG <- config::get(file = "config.yml")

SEASONS  <- CFG$seasons$first:CFG$seasons$last
WINDOW   <- unlist(CFG$window)
THR      <- unlist(CFG$wp_thresholds)
LOW      <- CFG$comeback_low_wp
B        <- CFG$bootstrap_reps
MIN_RANK_CHANCES <- CFG$min_rank_opportunities
MIN_DB   <- CFG$min_dropbacks_chart
BAYES    <- CFG$bayes

RAW  <- CFG$paths$raw
PROC <- CFG$paths$processed
OUT  <- CFG$paths$outputs
PBP_FILE <- file.path(RAW, sprintf("pbp_%d_%d.rds", min(SEASONS), max(SEASONS)))
