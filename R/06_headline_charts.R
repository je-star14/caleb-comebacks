# Headline charts for the README, in plain terms (no intervals):
# 1. comeback_rates.png   model-expected v league v Caleb, per WP threshold
# 2. beat_the_odds.png    how many of his 14 comeback spots a QB matching the model would win
# 3. late_scatter.png     WPA v QB EPA per dropback when trailing late, every qualifying QB
# 4. comeback_pie.png     who produced the WP swing in his comebacks v all comebacks

source(file.path("R", "analysis_helpers.R"))
summ <- fread(file.path(OUT, "caleb_summary.csv"))

# ---- 1 and 2: beat-the-odds numbers ---------------------------------------------------------
odds <- rbindlist(lapply(THR, function(t) {
  col <- paste0("cross_wp_", t * 100)
  g <- team_games[comeback_qb == CALEB & season %in% WINDOW & !is.na(get(col))]
  p <- g[[col]]
  pr <- prob_at_least(p, sum(g$team_win))
  data.table(threshold = t, games = nrow(g), wins = sum(g$team_win), expected_wins = sum(p),
             p_at_least = pr, one_in = round(1 / pr))
}))
fwrite(odds, file.path(OUT, "beat_the_odds.csv"))
print(odds)

rates <- summ[wp_version == "vegas", .(threshold, `Model expected` = expected, `League rate 2016-26` = league,
                                       `Caleb Williams` = raw)]
rl <- melt(rates, id.vars = "threshold", variable.name = "series", value.name = "rate")
rl <- merge(rl, odds[, .(threshold, games, wins, one_in)], by = "threshold")
rl[, panel := factor(sprintf("Win probability fell below %d%%\nCaleb won %d of %d (about 1 in %d for a QB matching the model)",
                             threshold * 100, wins, games, one_in))]
rl[, series := factor(series, c("Model expected", "League rate 2016-26", "Caleb Williams"))]
p1 <- ggplot(rl, aes(series, rate, fill = series)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = fmt_pct(rate)), vjust = -0.4, size = 3.6, colour = COL_TEXT) +
  facet_wrap(~panel, nrow = 1) +
  scale_fill_manual(values = c(COL_ALT, COL_LEAGUE, COL_CALEB), guide = "none") +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), expand = expansion(mult = c(0, 0.12))) +
  labs(title = "From losing positions, Caleb Williams has won far more often than the model expects",
       subtitle = "Share of games won after the Bears' win probability first dropped below each level, 2025 to 2026 week 12.\nModel expected = the win probability at that moment, averaged over his games.",
       x = NULL, y = "Games won",
       caption = "Win probability from nflfastR, adjusted for the pre-game point spread. Regular season and playoffs.") +
  theme_proj() + theme(strip.text = element_text(size = 8.5), panel.grid.major.x = element_blank(),
                       axis.text.x = element_text(size = 8))
ggsave(file.path(OUT, "comeback_rates.png"), p1, width = 11, height = 5.2, dpi = 150)

# Distribution of wins from his 14 spots below 20%, if each was won at the model's probability.
g20 <- team_games[comeback_qb == CALEB & season %in% WINDOW & !is.na(cross_wp_20)]
d <- data.table(wins = 0:nrow(g20), prob = win_count_dist(g20$cross_wp_20))
d[, actual := wins >= sum(g20$team_win)]
o20 <- odds[threshold == 0.2]
p2 <- ggplot(d, aes(factor(wins), prob, fill = actual)) +
  geom_col(width = 0.75) +
  geom_text(data = d[prob >= 0.005], aes(label = fmt_pct(prob)), vjust = -0.4, size = 3, colour = COL_TEXT) +
  scale_fill_manual(values = c(`FALSE` = COL_LEAGUE, `TRUE` = COL_CALEB), guide = "none") +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), expand = expansion(mult = c(0, 0.1))) +
  annotate("text", x = o20$wins + 1.2, y = max(d$prob) * 0.75, hjust = 0, size = 3.6, colour = COL_TEXT,
           label = sprintf("Caleb won %d.\n%d or more happens about\n1 time in %d for a QB who\nmatches the model.",
                           o20$wins, o20$wins, o20$one_in)) +
  labs(title = "Caleb beat the odds: how often a QB matching the model wins this many",
       subtitle = sprintf("His %d games where Bears win probability fell below 20%%. Model expects %.1f wins. Bars: chance of each total.",
                          o20$games, o20$expected_wins),
       x = "Comeback wins out of 14", y = "Chance") +
  theme_proj() + theme(panel.grid.major.x = element_blank())
ggsave(file.path(OUT, "beat_the_odds.png"), p2, width = 9, height = 5, dpi = 150)

# ---- 3: late-trailing scatter ---------------------------------------------------------------
# Values are adjusted for sample size (02_comebacks.R): a QB with few late snaps is pulled towards the
# league average, because a handful of plays is mostly luck. Raw averages and ranks are kept alongside.
MIN_DB <- 30
rk <- fread(file.path(OUT, "qb_late_dropback_rankings.csv"))
lt <- merge(rk[metric == "late_trailing_wpa_per_dropback", .(qb, qb_name, dropbacks, wpa = eb, wpa_raw = raw)],
            rk[metric == "late_trailing_qb_epa_per_dropback", .(qb, epa = eb, epa_raw = raw)], by = "qb")
lt[, `:=`(is_caleb = qb == CALEB,
          wpa_rank = frank(-wpa, ties.method = "min"), epa_rank = frank(-epa, ties.method = "min"),
          wpa_rank_raw = frank(-wpa_raw, ties.method = "min"), epa_rank_raw = frank(-epa_raw, ties.method = "min"))]
fwrite(lt[order(wpa_rank)], file.path(OUT, "late_scatter_qbs.csv"))
cal <- lt[is_caleb == TRUE]
cat(sprintf("Late trailing, %d QBs with %d+ dropbacks: Caleb WPA rank %d (raw %d), EPA rank %d (raw %d)\n",
            nrow(lt), MIN_DB, cal$wpa_rank, cal$wpa_rank_raw, cal$epa_rank, cal$epa_rank_raw))
lab <- lt[is_caleb | wpa_rank <= 4 | epa_rank <= 4 | wpa_rank > nrow(lt) - 2]
p3 <- ggplot(lt, aes(wpa, epa)) +
  geom_vline(xintercept = mean(lt$wpa), colour = "#cccccc", linetype = 2) +
  geom_hline(yintercept = mean(lt$epa), colour = "#cccccc", linetype = 2) +
  geom_point(data = lt[is_caleb == FALSE], aes(size = dropbacks), colour = COL_LEAGUE, alpha = 0.85) +
  geom_point(data = cal, aes(size = dropbacks), colour = COL_CALEB, stroke = 1.2, shape = 21, fill = COL_CALEB) +
  scale_size_area(max_size = 6, name = "Late, trailing dropbacks") +
  # No ggrepel here: labels sit above their point, except where a neighbour is directly above.
  # Crowded top-right corner: Prescott's name goes under his dot, Nix's above his.
  geom_text(data = lab[is_caleb == FALSE], aes(label = qb_name,
                                               vjust = fifelse(qb_name == "D.Prescott", 1.9, -0.9)),
            size = 3, colour = "#666666") +
  annotate("segment", x = cal$wpa, y = cal$epa - 0.006, xend = cal$wpa, yend = cal$epa - 0.052,
           colour = COL_CALEB, linewidth = 0.4) +
  annotate("text", x = cal$wpa + 0.0001, y = cal$epa - 0.054, hjust = 1, vjust = 1, size = 3.4,
           fontface = "bold", colour = COL_TEXT,
           label = sprintf("Caleb Williams\n%s in WPA, %s in EPA of %d", scales::ordinal(cal$wpa_rank),
                           scales::ordinal(cal$epa_rank), nrow(lt))) +
  scale_x_continuous(breaks = seq(-0.002, 0.008, 0.002), labels = function(x) sprintf("%+.1f%%", 100 * x)) +
  guides(size = guide_legend(override.aes = list(colour = COL_LEAGUE))) +
  labs(title = "Trailing late, Caleb adds more win probability per dropback than any other QB",
       subtitle = sprintf("Per dropback in the 4th quarter or overtime when down by 1 to 16 points (one or two scores), 2025-26.\nQBs with %d+ such dropbacks. Adjusted for sample size: QBs with few of these snaps are pulled towards the average.\nDashed lines = average.", MIN_DB),
       x = "Win probability added per dropback (adjusted)", y = "QB EPA per dropback (adjusted)",
       caption = {
         above <- lt[wpa_rank_raw < cal$wpa_rank_raw | epa_rank_raw < cal$epa_rank_raw]$dropbacks
         sprintf("On raw averages Caleb is %s in WPA and %s in EPA; the QBs above him had fewer of these snaps (%d to %d, against his %d).",
                 scales::ordinal(cal$wpa_rank_raw), scales::ordinal(cal$epa_rank_raw), min(above), max(above), cal$dropbacks)
       }) +
  theme_proj() + theme(legend.position = "bottom")
ggsave(file.path(OUT, "late_scatter.png"), p3, width = 9, height = 6.5, dpi = 150)

# ---- 4: pie of who produced the comebacks ---------------------------------------------------
sh <- fread(file.path(OUT, "swing_shares.csv"))
sh <- melt(sh, id.vars = "source", variable.name = "group", value.name = "share")[source != "other"]
labs_src <- c(qb_dropbacks = "QB dropbacks", other_offence = "Runs and other offence",
              defence_takeaways = "Defence: takeaways", defence_other = "Defence: other stops",
              special_teams = "Special teams")
sh[, src := factor(labs_src[source], labs_src)]
sh[, group := factor(fifelse(grepl("Caleb", group), "Caleb Williams' 8 comebacks, 2025-26",
                             "All NFL comebacks, 2016-26"),
                     c("Caleb Williams' 8 comebacks, 2025-26", "All NFL comebacks, 2016-26"))]
setorder(sh, group, src)
p4 <- ggplot(sh, aes(x = 1, y = share, fill = src)) +
  geom_col(width = 1, colour = "white", linewidth = 0.8) +
  geom_text(aes(label = fmt_pct(share)), position = position_stack(vjust = 0.5), size = 3.8, colour = "white",
            fontface = "bold") +
  coord_polar(theta = "y", direction = -1) +
  facet_wrap(~group) +
  scale_fill_manual(values = setNames(c(COL_CALEB, COL_ALT, "#00b894", "#d28e05", "#e24d8b"), labs_src), name = NULL) +
  labs(title = "Who made the comebacks?",
       subtitle = "Share of the win probability gained from the team's lowest point to the final whistle.\nCaleb's own dropbacks did less of the work than a typical comeback QB; the run game, defence and kicking units did more.",
       caption = "Comebacks = wins after spread-adjusted win probability fell below 30%. Takeaways = opponent drives ending in a turnover.") +
  theme_void(base_size = 11) +
  theme(plot.title = element_text(face = "bold", colour = COL_TEXT), plot.subtitle = element_text(colour = "#666666"),
        plot.caption = element_text(colour = "#666666", hjust = 0), strip.text = element_text(face = "bold", size = 11),
        legend.position = "bottom", plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(10, 10, 10, 10))
ggsave(file.path(OUT, "comeback_pie.png"), p4, width = 9, height = 5.6, dpi = 150)
