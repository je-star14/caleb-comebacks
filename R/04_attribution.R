# Who produced the win-probability swing in each comeback? From the team's lowest (spread-adjusted)
# WP to the final whistle, each play's change in team WP is credited to: the credited QB's dropbacks,
# other offence (designed runs, other passers), defence takeaways (opponent drives ending in a
# turnover), other defence (stops, opponent mistakes short of a turnover), special teams (both sides),
# and other (timeouts, end of quarter). Shares sum to 1 per game by construction.

source(file.path("R", "analysis_helpers.R"))
swing <- readRDS(file.path("data", "processed", "swing.rds"))

LOW <- 0.3
cbk <- team_games[team_win == 1 & min_wp < LOW, .(game_id, team, season, week, season_type, opp, min_wp,
                                                   comeback_qb, team_score, opp_score)]
sw <- swing[cbk, on = .(game_id, team), nomatch = 0]
by_src <- sw[, .(dwp = sum(team_dwp)), by = .(game_id, team, comeback_qb, season, source)]
tot <- by_src[, .(total = sum(dwp)), by = .(game_id, team)]
by_src <- merge(by_src, tot, by = c("game_id", "team"))
by_src[, share := dwp / total]
sources <- c("qb_dropbacks", "other_offence", "defence_takeaways", "defence_other", "special_teams", "other")
full <- CJ(gt = unique(paste(by_src$game_id, by_src$team)), source = sources)
full[, c("game_id", "team") := tstrsplit(gt, " ")]
by_src <- merge(full[, .(game_id, team, source)], by_src, by = c("game_id", "team", "source"), all.x = TRUE)
by_src[is.na(dwp), `:=`(dwp = 0, share = 0)]
by_src[, c("comeback_qb", "season", "total") := .(comeback_qb[!is.na(comeback_qb)][1], season[!is.na(season)][1],
                                                  total[!is.na(total)][1]), by = .(game_id, team)]

# Pooled share = sum of WP gained from the source / total WP gained, over a set of games.
pooled <- function(d) d[, .(share = sum(dwp) / sum(total)), by = source]
league <- pooled(by_src)[, group := "All comebacks 2016-26"]
cal <- by_src[comeback_qb == CALEB & season %in% WINDOW]
caleb <- pooled(cal)[, group := "Caleb Williams 2025-26"]
share_tab <- dcast(rbind(league, caleb), source ~ group, value.var = "share")

# Bootstrap Caleb's QB-dropback share over his comeback games, and compare with every QB's share.
cq <- cal[source == "qb_dropbacks"]
bt <- boot_ratio(cq$dwp, cq$total, B = B, seed = 41)
qb_share <- by_src[source == "qb_dropbacks", .(games = .N, share = sum(dwp) / sum(total)), by = comeback_qb][games >= 8]
pct <- mean(qb_share[comeback_qb != CALEB]$share < sum(cq$dwp) / sum(cq$total))
league_q <- league[source == "qb_dropbacks"]$share

att <- data.table(caleb_comeback_games = uniqueN(cal$game_id),
                  caleb_qb_share = sum(cq$dwp) / sum(cq$total), lo = bt$lo, hi = bt$hi,
                  league_qb_share = league_q,
                  pctile_vs_qbs_8plus_comebacks_2016_26 = pct, n_qbs = nrow(qb_share))
fwrite(share_tab, file.path(OUT, "swing_shares.csv"))
fwrite(att, file.path(OUT, "caleb_qb_share.csv"))
print(share_tab); print(att)

# Per game for the Bears.
bears <- dcast(cal, game_id + total ~ source, value.var = "share")
bears <- merge(bears, cbk[, .(game_id, team, opp, week, season, season_type, min_wp, team_score, opp_score)][team == "CHI"],
               by = "game_id")
setorder(bears, season, week)
fwrite(bears, file.path(OUT, "bears_comeback_swing.csv"))

# Chart: stacked share of the swing per Bears comeback, with the league average on top.
lab <- c(qb_dropbacks = "Caleb's dropbacks (QB for the league bar)", other_offence = "Other offence (runs etc)",
         defence_takeaways = "Defence: takeaways", defence_other = "Defence: other stops",
         special_teams = "Special teams", other = "Other")
bears <- merge(bears, team_games[team == "CHI", .(game_id, is_home)], by = "game_id")
bears[, game := sprintf("%d wk %d%s %s %s, %d-%d (low %s)", season, week,
                        fifelse(season_type == "POST", " (playoffs)", ""), fifelse(is_home, "v", "at"), opp,
                        team_score, opp_score, fmt_pct(min_wp))]
LEAGUE_LAB <- "League average, all comebacks 2016-26"
gl <- merge(cal[, .(game_id, src = source, share)], bears[, .(game_id, game)], by = "game_id")
gl <- rbind(gl[, .(game, src, share)], league[, .(game = LEAGUE_LAB, src = source, share)])
gl <- gl[src != "other"]
gl[, game := factor(game, c(rev(bears$game), LEAGUE_LAB))]
gl[, src_lab := factor(unname(lab[as.character(src)]), rev(lab))]
pal <- setNames(c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#cccccc"), lab)
p <- ggplot(gl, aes(share, game, fill = src_lab)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.4) +
  geom_vline(xintercept = 0, colour = "#666666", linewidth = 0.3) +
  scale_fill_manual(values = pal, name = NULL, breaks = unname(lab[lab != "Other"])) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) +
  labs(title = "Where each Bears comeback came from",
       subtitle = "Share of the win-probability gain from the Bears' lowest point to the final whistle.\nBars past 100% are offset by plays that cost WP (left of zero).",
       x = "Share of the WP gain", y = NULL,
       caption = "Spread-adjusted WP. Comebacks = wins after WP fell below 30%. Defence takeaways = opponent drives ending in a turnover.") +
  theme_proj() + theme(legend.position = "bottom") + guides(fill = guide_legend(nrow = 2))
ggsave(file.path(OUT, "bears_swing_attribution.png"), p, width = 10, height = 6, dpi = 150)
