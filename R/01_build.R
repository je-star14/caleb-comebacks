# Build the analysis tables from play-by-play.
# Outputs (data/processed/):
#   team_games.rds  one row per team-game: min WP, first-crossing WP per threshold, result, credited QB
#   drives.rds      one row per offensive drive with late-game flags and the drive's QB
#   dropbacks.rds   every QB dropback with WPA, QB EPA and the late-and-trailing flag
#   swing.rds       plays from the minimum-WP point to the end, for every team-game, with credit source

suppressPackageStartupMessages(library(data.table))
source(file.path("R", "features.R"))

out <- file.path("data", "processed")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
pbp <- readRDS(file.path("data", "raw", "pbp_2016_2026.rds"))
pbp <- pbp[season_type %in% c("REG", "POST")]
THR <- c(0.1, 0.2, 0.3)

# QB of record on each play: `id` is the passer, or the runner on scrambles and sacks.
pbp[, qb_id := fifelse(!is.na(qb_dropback) & qb_dropback == 1, id, NA_character_)]
qb_names <- pbp[!is.na(qb_id), .N, by = .(qb_id, qb_name = name)][order(-N)][!duplicated(qb_id), .(qb_id, qb_name)]

# ---- Team-game table, for both WP versions --------------------------------------------------
summarise_games <- function(tp, suffix) {
  tp[, idx := seq_len(.N), by = .(game_id, team)]
  g <- tp[, c(comeback_summary(team_wp, game_seconds_remaining, play_id, THR),
              list(min_idx = idx[which.min(team_wp)])), by = .(game_id, team)]
  setnames(g, setdiff(names(g), c("game_id", "team")),
           paste0(setdiff(names(g), c("game_id", "team")), suffix))
  g
}

tp_v <- team_perspective(pbp, "vegas_home_wp", "vegas_wpa")
tp_r <- team_perspective(pbp, "home_wp", "wpa")
g_v <- summarise_games(tp_v, "")
g_r <- summarise_games(tp_r, "_raw")

meta <- tp_v[, .(season = season[1], season_type = season_type[1], week = week[1],
                 game_date = game_date[1], opp = opp[1], is_home = is_home[1],
                 team_win = team_win[1], tie = result[1] == 0,
                 team_score = fifelse(is_home[1], home_score[1], away_score[1]),
                 opp_score = fifelse(is_home[1], away_score[1], home_score[1])),
             by = .(game_id, team)]

# Credited QB: most dropbacks after the (vegas) minimum-WP play, else most in the game.
tp_v <- merge(tp_v, g_v[, .(game_id, team, min_idx)], by = c("game_id", "team"))
qbs <- tp_v[, .(comeback_qb = comeback_qb(qb_id[has_ball], qb_dropback[has_ball], (idx >= min_idx)[has_ball]),
                game_qb = comeback_qb(qb_id[has_ball], qb_dropback[has_ball], rep(FALSE, sum(has_ball)))),
            by = .(game_id, team)]

team_games <- Reduce(function(a, b) merge(a, b, by = c("game_id", "team")), list(meta, g_v, g_r, qbs))
team_games <- merge(team_games, qb_names, by.x = "comeback_qb", by.y = "qb_id", all.x = TRUE)
stopifnot(!anyDuplicated(team_games[, .(game_id, team)]))

# ---- Swing attribution: plays from the minimum onwards --------------------------------------
swing <- tp_v[idx >= min_idx]
swing <- merge(swing, qbs[, .(game_id, team, comeback_qb)], by = c("game_id", "team"))
swing[, source := swing_source(has_ball, special_teams_play, qb_dropback, qb_id, comeback_qb, posteam, play_type)]
# Split defense into takeaways (opponent drive ends in a turnover) and everything else.
swing[source == "defense" & fixed_drive_result %in% c("Turnover", "Opp touchdown"), source := "defense_takeaways"]
swing[source == "defense", source := "defense_other"]
swing <- swing[, .(game_id, team, play_id, qtr, game_seconds_remaining, team_wp, team_wpa, team_dwp, source,
                   posteam, desc)]

# ---- Drives ---------------------------------------------------------------------------------
dr <- pbp[!is.na(posteam) & !is.na(fixed_drive)]
drives <- dr[, .(season = season[1], season_type = season_type[1],
                 start_qtr = qtr[1],
                 start_diff = score_differential[!is.na(score_differential)][1],
                 end_diff = tail(score_differential_post[!is.na(score_differential_post)], 1),
                 drive_result = fixed_drive_result[1],
                 drive_qb = comeback_qb(qb_id, qb_dropback, rep(FALSE, .N)),
                 dropbacks = sum(qb_dropback == 1, na.rm = TRUE),
                 home_team = home_team[1], result = result[1]),
             by = .(game_id, team = posteam, fixed_drive)]
# Drives that start with a kick-off are labelled with the kicking team as posteam in some rows;
# keep the posteam that has most plays in the drive.
drives[, team_win := as.integer(fifelse(team == home_team, result > 0, result < 0))]
drives <- cbind(drives, drives[, late_drive_flags(start_qtr, start_diff, end_diff, drive_result, team_win)])
drives <- merge(drives, team_games[, .(game_id, team, game_qb)], by = c("game_id", "team"), all.x = TRUE)
drives[is.na(drive_qb), drive_qb := game_qb]

# ---- Dropbacks ------------------------------------------------------------------------------
dropbacks <- pbp[!is.na(qb_id), .(game_id, play_id, season, season_type, week, game_date,
                                  team = posteam, qb_id, qtr, score_differential, wpa, vegas_wpa,
                                  qb_epa)]
dropbacks[, late_trailing := is_late_trailing(qtr, score_differential, 1)]

# ---- Data checks ----------------------------------------------------------------------------
cat("Team-games:", nrow(team_games), " | games:", uniqueN(team_games$game_id), "\n")
cat("Credited QB missing:", sum(is.na(team_games$comeback_qb)), "\n")
cat("Swing sum check (comebacks <30%): mean of sum(team_dwp) vs 1 - min_wp\n")
chk <- swing[, .(swing = sum(team_dwp)), by = .(game_id, team)][
  team_games[team_win == 1 & min_wp < 0.3, .(game_id, team, min_wp)], on = .(game_id, team)]
print(chk[, .(mean_sum_wpa = mean(swing), mean_gap = mean(1 - min_wp), corr = cor(swing, 1 - min_wp))])
print(team_games[, .(games = .N, below30 = sum(min_wp < 0.3, na.rm = TRUE),
                     comeback30 = sum(min_wp < 0.3 & team_win == 1, na.rm = TRUE)), by = season][order(season)])
cat("Late opportunities:", sum(drives$late_opp), " go-ahead:", sum(drives$go_ahead), " GWD:", sum(drives$gwd), "\n")
cat("Late-trailing dropbacks:", sum(dropbacks$late_trailing), "\n")

saveRDS(team_games, file.path(out, "team_games.rds"))
saveRDS(drives, file.path(out, "drives.rds"))
saveRDS(dropbacks, file.path(out, "dropbacks.rds"))
saveRDS(swing, file.path(out, "swing.rds"))
saveRDS(qb_names, file.path(out, "qb_names.rds"))
