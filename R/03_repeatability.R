# Is comeback / late-game performance a repeatable QB trait at all?
# 1. Year to year: the same QB's metric in season s against season s+1 (2016-2026).
# 2. Split half: each QB's games 2016-2026 split odd / even by date; correlation between halves.
# 3. Cross-prediction: does a QB's ordinary EPA per dropback in one half predict his late-game
#    metric in the other half better than the late-game metric itself does?
# Benchmark: overall QB EPA per dropback, which is known to be repeatable, shows the test has power.

source(file.path("R", "analysis_helpers.R"))

fisher_ci <- function(r, n) {
  if (is.na(r) || n < 4) return(c(NA_real_, NA_real_))
  z <- atanh(r); se <- 1 / sqrt(n - 3)
  tanh(z + c(-1, 1) * qnorm(0.95) * se)
}

# Per QB-game building blocks, labelled by season and by split half.
games <- unique(dropbacks[, .(qb = qb_id, game_id, game_date, season)])
games[, half := split_half(paste(game_date, game_id)), by = qb]

cb <- function(t) {
  col <- paste0("cross_wp_", t * 100)
  team_games[!is.na(get(col)), .(qb = comeback_qb, game_id, k = team_win, e = get(col), n = 1L)]
}
pieces <- list(
  comeback_oe_below_20 = list(d = cb(0.2), min_season = 4, min_half = 6, kind = "oe"),
  comeback_oe_below_30 = list(d = cb(0.3), min_season = 5, min_half = 8, kind = "oe"),
  go_ahead_rate = list(d = drives[late_opp == TRUE, .(qb = drive_qb, game_id, k = as.integer(go_ahead), e = 0, n = 1L)],
                       min_season = 5, min_half = 10, kind = "rate"),
  late_trailing_wpa = list(d = dropbacks[late_trailing == TRUE & !is.na(wpa), .(qb = qb_id, game_id, k = wpa, e = 0, n = 1L)],
                           min_season = 20, min_half = 40, kind = "rate"),
  late_trailing_qb_epa = list(d = dropbacks[late_trailing == TRUE & !is.na(qb_epa), .(qb = qb_id, game_id, k = qb_epa, e = 0, n = 1L)],
                              min_season = 20, min_half = 40, kind = "rate"),
  overall_qb_epa = list(d = dropbacks[!is.na(qb_epa), .(qb = qb_id, game_id, k = qb_epa, e = 0, n = 1L)],
                        min_season = 200, min_half = 400, kind = "rate")
)

agg <- function(d, by) d[, .(val = (sum(k) - sum(e)) / sum(n), n = sum(n)), by = by]

rep_rows <- list(); halves_all <- list()
for (nm in names(pieces)) {
  p <- pieces[[nm]]
  d <- merge(p$d, games[, .(qb, game_id, season, half)], by = c("qb", "game_id"))
  # Year to year
  s <- agg(d, c("qb", "season"))[n >= p$min_season]
  pair <- merge(s, s[, .(qb, season = season - 1, val_next = val)], by = c("qb", "season"))
  r_yy <- cor(pair$val, pair$val_next)
  # Split half
  h <- dcast(agg(d, c("qb", "half")), qb ~ half, value.var = c("val", "n"))
  h <- h[n_A >= p$min_half & n_B >= p$min_half]
  r_sh <- cor(h$val_A, h$val_B)
  halves_all[[nm]] <- h[, .(qb, metric = nm, A = val_A, B = val_B)]
  rep_rows[[nm]] <- data.table(metric = nm, design = c("year_to_year", "split_half"),
                               r = c(r_yy, r_sh), n_qbs = c(nrow(pair), nrow(h)),
                               lo = c(fisher_ci(r_yy, nrow(pair))[1], fisher_ci(r_sh, nrow(h))[1]),
                               hi = c(fisher_ci(r_yy, nrow(pair))[2], fisher_ci(r_sh, nrow(h))[2]),
                               full_sample_reliability = c(NA, spearman_brown(r_sh)))
}
reps <- rbindlist(rep_rows)
fwrite(reps, file.path(OUT, "repeatability.csv"))
print(reps)

# Cross-prediction: half-A overall EPA vs half-A late metric, predicting the half-B late metric.
hw <- dcast(rbindlist(halves_all), qb ~ metric, value.var = c("A", "B"))
xp <- rbindlist(lapply(setdiff(names(pieces), "overall_qb_epa"), function(m) {
  a_self <- hw[[paste0("A_", m)]]; b_self <- hw[[paste0("B_", m)]]
  a_epa <- hw[["A_overall_qb_epa"]]; b_epa <- hw[["B_overall_qb_epa"]]
  ok <- !is.na(a_self) & !is.na(b_self) & !is.na(a_epa) & !is.na(b_epa)
  data.table(metric = m, n_qbs = sum(ok),
             r_self = mean(c(cor(a_self[ok], b_self[ok]), cor(b_self[ok], a_self[ok]))),
             r_from_overall_epa = mean(c(cor(a_epa[ok], b_self[ok]), cor(b_epa[ok], a_self[ok]))))
}))
fwrite(xp, file.path(OUT, "cross_prediction.csv"))
print(xp)

# Shrinkage-implied reliability of Caleb's own samples: n / (n + prior strength).
cs <- fread(file.path(OUT, "caleb_summary.csv"))
rel <- cs[!is.na(prior_strength), .(metric, opps, prior_strength, reliability = opps / (opps + prior_strength))]
fwrite(rel, file.path(OUT, "caleb_sample_reliability.csv"))
print(rel)

# Chart: repeatability with 90% intervals, benchmark included.
lab <- c(comeback_oe_below_20 = "Comeback wins over expected (<20% WP)",
         comeback_oe_below_30 = "Comeback wins over expected (<30% WP)",
         go_ahead_rate = "Late go-ahead drive rate",
         late_trailing_wpa = "WPA per dropback, trailing late",
         late_trailing_qb_epa = "QB EPA per dropback, trailing late",
         overall_qb_epa = "QB EPA per dropback, all plays (benchmark)")
reps[, label := factor(lab[metric], rev(lab))]
reps[, design := factor(fifelse(design == "year_to_year", "Season to next season", "Split half (odd v even games)"),
                        c("Season to next season", "Split half (odd v even games)"))]
p <- ggplot(reps, aes(r, label, colour = design)) +
  geom_vline(xintercept = 0, colour = "#bbbbbb") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.7, orientation = "y",
                position = position_dodge(0.5)) +
  geom_point(size = 2.6, position = position_dodge(0.5)) +
  geom_text(aes(label = sprintf("%.2f", r)), position = position_dodge(0.5), vjust = -1.1, size = 3,
            colour = COL_TEXT, show.legend = FALSE) +
  scale_colour_manual(values = c(COL_CALEB, COL_ALT), name = NULL) +
  labs(title = "Comeback and late-game results barely repeat; ordinary QB play does",
       subtitle = "Correlation of each QB metric with itself, 90% intervals.
QBs 2016-2026 with enough plays in both periods.",
       x = "Correlation (r)", y = NULL) +
  theme_proj() + theme(legend.position = "top")
ggsave(file.path(OUT, "repeatability.png"), p, width = 9, height = 5, dpi = 150)
