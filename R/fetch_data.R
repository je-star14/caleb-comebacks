# Fetch nflverse play-by-play 2016-2026 (the nflfastR data that NFL Savant republishes as CSVs,
# https://nflsavant.com/about), keeping only the columns this project uses.
# Output: data/raw/pbp_2016_2026.rds

suppressPackageStartupMessages({
  library(nflreadr)
  library(data.table)
})
source(file.path("R", "features.R"))

raw_dir <- file.path("data", "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

pbp <- rbindlist(lapply(2016:2026, function(s) {
  d <- as.data.table(load_pbp(s))
  miss <- setdiff(PBP_COLS, names(d))
  if (length(miss)) cat(s, "missing columns:", paste(miss, collapse = ", "), "\n")
  cat(s, nrow(d), "plays\n")
  d[, intersect(PBP_COLS, names(d)), with = FALSE]
}), fill = TRUE)

saveRDS(pbp, file.path(raw_dir, "pbp_2016_2026.rds"))
cat("Saved", nrow(pbp), "plays,", uniqueN(pbp$game_id), "games\n")
print(pbp[, .(games = uniqueN(game_id), max_week = max(week)), by = .(season, season_type)][order(season, season_type)])
