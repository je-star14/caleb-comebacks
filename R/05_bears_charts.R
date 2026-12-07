# Win-probability chart for each Bears comeback with Caleb Williams at QB, 2025-26
# (wins after the Bears' spread-adjusted WP fell below 30%). One combined figure plus one file per game.

source(file.path("R", "analysis_helpers.R"))
pbp <- readRDS(file.path("data", "raw", "pbp_2016_2026.rds"))

cb <- team_games[team == "CHI" & season %in% WINDOW & comeback_qb == CALEB & team_win == 1 & min_wp < 0.3][order(season, week)]
tp <- team_perspective(pbp[game_id %in% cb$game_id], "vegas_home_wp", "vegas_wpa")[team == "CHI"]
tp[, ot_len := fifelse(season_type == "POST" | season < 2017, 900, 600)]
tp[, mins := game_elapsed(qtr, game_seconds_remaining, ot_len) / 60]
tp <- merge(tp, cb[, .(game_id, min_play_id)], by = "game_id")

cb[, title := sprintf("%d wk %d%s: %s %s, %d-%d", season, week, fifelse(season_type == "POST", " (playoffs)", ""),
                      fifelse(is_home, "v", "at"), opp, team_score, opp_score)]
tp <- merge(tp, cb[, .(game_id, title)], by = "game_id")
tp[, title := factor(title, cb$title)]

low <- tp[play_id == min_play_id]
# Biggest single-snap WP gain after the low point.
big <- tp[play_id >= min_play_id][order(-team_dwp)][, .SD[1], by = game_id]
big[, short := sprintf("+%s: %s", fmt_pct(team_dwp), sub("^\\([^)]*\\) ", "", substr(desc, 1, 95)))]

plot_wp <- function(d, l, b, facet = TRUE) {
  p <- ggplot(d, aes(mins, team_wp)) +
    annotate("rect", xmin = 45, xmax = 60, ymin = 0, ymax = 1, fill = "#f4f4f4") +
    geom_hline(yintercept = 0.5, colour = "#cccccc", linewidth = 0.3) +
    geom_step(colour = COL_CALEB, linewidth = 0.7) +
    geom_point(data = b, aes(mins, team_wp + team_dwp), colour = COL_ALT, size = 2.4) +
    geom_point(data = l, colour = COL_TEXT, size = 2.4) +
    geom_text(data = l, aes(label = paste0("low ", fmt_pct(team_wp))), vjust = 1.8, size = 3, colour = COL_TEXT) +
    scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(-0.08, 1), breaks = c(0, .25, .5, .75, 1)) +
    scale_x_continuous(breaks = c(0, 15, 30, 45, 60), labels = c("Q1", "Q2", "Q3", "Q4", "60")) +
    labs(x = "Game time (minutes, Q4 shaded)", y = "Bears win probability") +
    theme_proj()
  if (facet) p + facet_wrap(~title, ncol = 2) else p
}

p_all <- plot_wp(tp, low, big) +
  labs(title = "Every Bears comeback with Caleb Williams, 2025-26",
       subtitle = "Spread-adjusted Bears win probability. Black dot = lowest point. Orange dot = biggest single-snap gain after it.")
ggsave(file.path(OUT, "bears_comebacks_wp.png"), p_all, width = 10, height = 2.4 * ceiling(nrow(cb) / 2) + 1, dpi = 150)

for (g in cb$game_id) {
  t <- cb[game_id == g]$title
  pg <- plot_wp(tp[game_id == g], low[game_id == g], big[game_id == g], facet = FALSE) +
    labs(title = paste("Bears comeback:", t),
         subtitle = paste("Biggest snap after the low point", big[game_id == g]$short),
         caption = "Spread-adjusted win probability (nflfastR vegas_wp). Black dot = lowest point.")
  ggsave(file.path(OUT, "bears_comebacks", paste0(g, ".png")), pg, width = 9, height = 4.5, dpi = 150)
}

fwrite(merge(cb[, .(game_id, title, min_wp, min_secs)], big[, .(game_id, biggest_play = short)], by = "game_id"),
       file.path(OUT, "bears_comebacks.csv"))
print(merge(cb[, .(game_id, title, low = round(min_wp, 3))], big[, .(game_id, biggest_play = short)], by = "game_id"))
