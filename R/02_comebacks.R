# Caleb Williams against every QB: comeback wins per opportunity (WP thresholds), late go-ahead and
# game-winning drives per opportunity, and QB WPA / EPA per dropback when trailing late.
# Empirical-Bayes shrinkage with priors fitted on all QB-seasons 2016-2026; game-level bootstrap
# intervals for Caleb; rank intervals by resampling every QB's games.

source(file.path("R", "analysis_helpers.R"))
MIN_RANK <- MIN_RANK_CHANCES   # opportunities in the window needed to be ranked (config.yml)

# ---- Generic binomial metric ----------------------------------------------------------------
# opp: one row per opportunity with qb, game_id, season, num (0/1 success), den (1), exp (optional)
binom_metric <- function(opp, label) {
  qs <- opp[, .(k = sum(num), n = sum(den)), by = .(qb, season)]
  prior <- fit_beta_binom(qs$k, qs$n)
  est_fun <- function(k, n) (prior$alpha + k) / (prior$alpha + prior$beta + n)

  win <- opp[season %in% WINDOW]
  w <- win[, .(k = sum(num), n = sum(den), exp = if ("exp" %in% names(win)) mean(exp) else NA_real_), by = qb]
  w <- cbind(w, w[, eb_binom(k, n, prior$alpha, prior$beta)])
  w[, `:=`(raw = k / n, qb_name = qb_label(qb))]
  ranked <- w[n >= MIN_RANK][order(-est)]
  ranked[, rank := frank(-est, ties.method = "min")]

  # Two-season spans 2016-2026 (consecutive seasons), for a long-run percentile.
  spans <- rbindlist(lapply(2016:2025, function(s) {
    opp[season %in% c(s, s + 1), .(k = sum(num), n = sum(den)), by = qb][, span := paste0(s, "-", s + 1)]
  }))
  spans <- spans[n >= MIN_RANK]
  spans[, est := est_fun(k, n)]

  cal <- w[qb == CALEB]
  cg <- win[qb == CALEB, .(num = sum(num), den = sum(den), exp = if ("exp" %in% names(win)) sum(exp) else 0), by = game_id]
  bt <- boot_ratio(cg$num, cg$den, B = B, seed = 11)
  oe <- boot_ratio(cg$num - cg$exp, cg$den, B = B, seed = 12)
  ranks <- rank_boot(win[qb %in% ranked$qb, .(qb, game_id, num, den)], est_fun, CALEB, B = B)
  other_spans <- spans[!(qb == CALEB & span == "2025-2026")]

  list(
    summary = data.table(
      metric = label, opps = cal$n, successes = cal$k, raw = cal$raw,
      raw_lo = bt$lo, raw_hi = bt$hi, expected = cal$exp,
      over_exp = if (!is.na(cal$exp)) cal$raw - cal$exp else NA_real_,
      over_exp_lo = if (!is.na(cal$exp)) oe$lo else NA_real_,
      over_exp_hi = if (!is.na(cal$exp)) oe$hi else NA_real_,
      league = sum(opp$num) / sum(opp$den),
      eb = cal$est, eb_lo = cal$lo, eb_hi = cal$hi,
      prior_mean = prior$mean, prior_strength = prior$strength,
      rank = ranked[qb == CALEB]$rank, of = nrow(ranked),
      rank_lo = quantile(ranks, 0.05, names = FALSE), rank_hi = quantile(ranks, 0.95, names = FALSE),
      p_top5 = mean(ranks <= 5),
      span_pctile = mean(other_spans$est < cal$est)),
    table = ranked[, .(metric = label, rank, qb_name, opps = n, successes = k, raw, expected = exp, eb = est, eb_lo = lo, eb_hi = hi)]
  )
}

# ---- A. WP comebacks ------------------------------------------------------------------------
res <- list(); tabs <- list()
for (v in c("vegas", "raw")) for (t in THR) {
  col <- paste0("cross_wp_", t * 100, if (v == "raw") "_raw" else "")
  opp <- team_games[!is.na(get(col)), .(qb = comeback_qb, game_id, season, num = team_win, den = 1L,
                                        exp = get(col))]
  lab <- sprintf("comeback_win_below_%d_%s", t * 100, v)
  r <- binom_metric(opp, lab)
  res[[lab]] <- r$summary[, `:=`(threshold = t, wp_version = v)]
  tabs[[lab]] <- r$table
}

# ---- B. Late drives -------------------------------------------------------------------------
late <- drives[late_opp == TRUE]
for (m in c("go_ahead", "gwd")) {
  opp <- late[, .(qb = drive_qb, game_id, season, num = as.integer(get(m)), den = 1L)]
  lab <- paste0(m, "_drive_rate")
  r <- binom_metric(opp, lab)
  res[[lab]] <- r$summary
  tabs[[lab]] <- r$table
}
# Game-level version: comeback wins with a 4th-quarter / OT go-ahead drive, per game with a late opp.
gwd_games <- late[, .(num = as.integer(any(gwd)), den = 1L), by = .(qb = game_qb, game_id, season)]
r <- binom_metric(gwd_games, "gwd_games_per_late_opp_game")
res[["gwd_games"]] <- r$summary; tabs[["gwd_games"]] <- r$table

summary_tab <- rbindlist(res, fill = TRUE)
fwrite(summary_tab, file.path(OUT, "caleb_summary.csv"))
fwrite(rbindlist(tabs), file.path(OUT, "qb_rankings_2025_2026.csv"))

# ---- C. QB WPA and EPA per dropback when trailing late (Q4/OT, down 1-16) --------------------
lt <- dropbacks[late_trailing == TRUE & !is.na(wpa)]
normal_metric <- function(col, label, min_qs = 20, min_rank = 30) {
  pg <- lt[!is.na(get(col)), .(s = sum(get(col)), n = .N), by = .(qb = qb_id, game_id, season)]
  sd_play <- sd(lt[[col]], na.rm = TRUE)
  qs <- pg[, .(x = sum(s) / sum(n), n = sum(n)), by = .(qb, season)][n >= min_qs]
  e <- eb_normal(qs$x, sd_play / sqrt(qs$n))
  est_fun <- function(k, n) { m <- k / n; se2 <- sd_play^2 / n; e$mu + e$tau^2 / (e$tau^2 + se2) * (m - e$mu) }
  win <- pg[season %in% WINDOW]
  w <- win[, .(k = sum(s), n = sum(n)), by = qb][, `:=`(raw = k / n, est = est_fun(k, n), qb_name = qb_label(qb))]
  ranked <- w[n >= min_rank][order(-est)][, rank := frank(-est, ties.method = "min")]
  cg <- win[qb == CALEB]
  bt <- boot_ratio(cg$s, cg$n, B = B, seed = 21)
  ranks <- rank_boot(win[qb %in% ranked$qb, .(qb, game_id, num = s, den = n)], est_fun, CALEB, B = B)
  cal <- w[qb == CALEB]
  list(summary = data.table(metric = label, opps = cal$n, raw = cal$raw, raw_lo = bt$lo, raw_hi = bt$hi,
                            league = sum(pg$s) / sum(pg$n), eb = cal$est,
                            shrink_weight = e$tau^2 / (e$tau^2 + sd_play^2 / cal$n), tau = e$tau,
                            rank = ranked[qb == CALEB]$rank, of = nrow(ranked),
                            rank_lo = quantile(ranks, 0.05, names = FALSE),
                            rank_hi = quantile(ranks, 0.95, names = FALSE)),
       table = ranked[, .(metric = label, rank, qb, qb_name, dropbacks = n, raw, eb = est)])
}
wpa_res <- normal_metric("wpa", "late_trailing_wpa_per_dropback")
epa_res <- normal_metric("qb_epa", "late_trailing_qb_epa_per_dropback")

# Is Caleb different late than he is normally? Late-trailing QB EPA minus all-dropback QB EPA.
overall <- dropbacks[season %in% WINDOW & !is.na(qb_epa), .(all_epa = mean(qb_epa), all_n = .N), by = .(qb = qb_id)]
late_w <- lt[season %in% WINDOW & !is.na(qb_epa), .(late_epa = mean(qb_epa), late_n = .N), by = .(qb = qb_id)]
clutch <- merge(overall, late_w, by = "qb")[late_n >= 30][, `:=`(gap = late_epa - all_epa, qb_name = qb_label(qb))][order(-gap)]
cg <- dropbacks[season %in% WINDOW & qb_id == CALEB & !is.na(qb_epa)]
gap_boot <- {
  pgc <- cg[, .(late_s = sum(qb_epa[late_trailing]), late_n = sum(late_trailing),
                all_s = sum(qb_epa), all_n = .N), by = game_id]
  set.seed(31)
  replicate(B, { i <- sample.int(nrow(pgc), nrow(pgc), TRUE)
                 sum(pgc$late_s[i]) / sum(pgc$late_n[i]) - sum(pgc$all_s[i]) / sum(pgc$all_n[i]) })
}
clutch_tab <- data.table(metric = "late_minus_overall_qb_epa", opps = clutch[qb == CALEB]$late_n,
                         raw = clutch[qb == CALEB]$gap,
                         raw_lo = quantile(gap_boot, 0.05, na.rm = TRUE, names = FALSE),
                         raw_hi = quantile(gap_boot, 0.95, na.rm = TRUE, names = FALSE),
                         league = weighted.mean(clutch$gap, clutch$late_n),
                         rank = which(clutch$qb == CALEB), of = nrow(clutch))

dropback_summary <- rbindlist(list(wpa_res$summary, epa_res$summary, clutch_tab), fill = TRUE)
fwrite(dropback_summary, file.path(OUT, "caleb_late_dropbacks.csv"))
fwrite(rbindlist(list(wpa_res$table, epa_res$table), fill = TRUE), file.path(OUT, "qb_late_dropback_rankings.csv"))
fwrite(clutch[, .(qb_name, late_n, late_epa, all_n, all_epa, gap)], file.path(OUT, "qb_late_minus_overall_epa.csv"))

# ---- D. Deficit-cap sensitivity: does the late-trailing ranking depend on where the cap sits? ----
# Same sample-size adjustment as section C, for caps of 8, 14, 16 (main) and no cap; ranks only.
cap_rank <- function(cap, col, min_qs = 20, min_rank = 30) {
  d <- dropbacks[!is.na(wpa) & !is.na(get(col)) & is_late_trailing(qtr, score_differential, 1, cap)]
  sd_play <- sd(d[[col]])
  qs <- d[, .(x = mean(get(col)), n = .N), by = .(qb_id, season)][n >= min_qs]
  e <- eb_normal(qs$x, sd_play / sqrt(qs$n))
  w <- d[season %in% WINDOW, .(raw = mean(get(col)), n = .N), by = qb_id][n >= min_rank]
  w[, est := e$mu + e$tau^2 / (e$tau^2 + sd_play^2 / n) * (raw - e$mu)]
  w[, `:=`(rank = frank(-est, ties.method = "min"), raw_rank = frank(-raw, ties.method = "min"))]
  cc <- w[qb_id == CALEB]
  data.table(cap = if (is.finite(cap)) cap else NA_real_, metric = col, dropbacks = cc$n,
             raw = cc$raw, adjusted = cc$est, rank = cc$rank, raw_rank = cc$raw_rank, of = nrow(w),
             leader = qb_label(w[rank == 1]$qb_id[1]))
}
cap_sens <- rbindlist(lapply(c(8, 14, 16, Inf), function(k) rbind(cap_rank(k, "wpa"), cap_rank(k, "qb_epa"))))
fwrite(cap_sens, file.path(OUT, "late_deficit_cap_sensitivity.csv"))
cat("\nLate-trailing deficit-cap sensitivity (cap NA = no cap):\n"); print(cap_sens)

cat("\nCaleb Williams id:", CALEB, "\n")
print(summary_tab[, .(metric, opps, successes, raw = round(raw, 3), lo = round(raw_lo, 3), hi = round(raw_hi, 3),
                      exp = round(expected, 3), league = round(league, 3), eb = round(eb, 3),
                      eb_lo = round(eb_lo, 3), eb_hi = round(eb_hi, 3), k0 = round(prior_strength),
                      rank, of, rank_lo, rank_hi, span_pct = round(span_pctile, 2))])
print(dropback_summary)

# ---- Charts ---------------------------------------------------------------------------------
# 1. Threshold sweep: Caleb's comeback-win rate vs expected and league, with 90% intervals.
sw <- summary_tab[!is.na(threshold)]
sw_long <- rbind(
  sw[, .(wp_version, threshold, series = "Caleb Williams 2025-26", y = raw, lo = raw_lo, hi = raw_hi)],
  sw[, .(wp_version, threshold, series = "Expected from WP at the low point", y = expected, lo = NA, hi = NA)],
  sw[, .(wp_version, threshold, series = "League 2016-26", y = league, lo = NA, hi = NA)])
sw_long[, version := fifelse(wp_version == "vegas", "Spread-adjusted WP (main)", "Plain WP (check)")]
sw_long[, version := factor(version, c("Spread-adjusted WP (main)", "Plain WP (check)"))]
lab_n <- sw[, .(wp_version, threshold, n = sprintf("%d of %d", successes, opps))]
lab_n[, version := factor(fifelse(wp_version == "vegas", "Spread-adjusted WP (main)", "Plain WP (check)"), levels(sw_long$version))]
p1 <- ggplot(sw_long, aes(factor(paste0("<", threshold * 100, "%")), y, colour = series)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.8, position = position_dodge(0.5), na.rm = TRUE) +
  geom_point(size = 3, position = position_dodge(0.5)) +
  geom_text(data = lab_n, aes(x = factor(paste0("<", threshold * 100, "%")), y = 0, label = n),
            inherit.aes = FALSE, size = 3, colour = "#666666", vjust = 0) +
  facet_wrap(~version) +
  scale_colour_manual(values = c(COL_CALEB, COL_ALT, COL_LEAGUE), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, NA)) +
  labs(title = "Caleb Williams wins more often after falling behind than the WP model expects",
       subtitle = "Share of games won after the Bears' win probability first fell below each threshold. 90% game-level bootstrap intervals.",
       x = "Bears win probability fell below", y = "Games won",
       caption = "Labels: comeback wins of opportunities for Caleb. Regular season and playoffs, 2025 to 2026 week 12.") +
  theme_proj() + theme(legend.position = "top")
ggsave(file.path(OUT, "threshold_sweep.png"), p1, width = 9, height = 5, dpi = 150)

# 2. Caterpillar: shrunk comeback-win rate below 20% (spread-adjusted) for every QB in 2025-26.
ct <- tabs[["comeback_win_below_20_vegas"]][order(eb)]
ct[, qb_name := factor(qb_name, qb_name)]
ct[, is_caleb := qb_name == "C.Williams"]
pr <- res[["comeback_win_below_20_vegas"]]
p2 <- ggplot(ct, aes(eb, qb_name, colour = is_caleb)) +
  geom_vline(xintercept = pr$prior_mean, colour = "#bbbbbb", linetype = 2) +
  geom_errorbar(aes(xmin = eb_lo, xmax = eb_hi), width = 0, linewidth = 0.6, orientation = "y") +
  geom_point(size = 2) +
  scale_colour_manual(values = c(`FALSE` = COL_LEAGUE, `TRUE` = COL_CALEB), guide = "none") +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) +
  labs(title = "Comeback-win rate after falling below 20% WP, shrunk, 2025-26",
       subtitle = sprintf("Empirical-Bayes estimate with 90%% interval. QBs with %3$d+ opportunities.
Prior from QB-seasons 2016-26: mean %1$s, worth %2$.0f games.",
                          fmt_pct(pr$prior_mean), pr$prior_strength, MIN_RANK),
       x = "Estimated comeback-win rate", y = NULL) +
  theme_proj() + theme(axis.text.y = element_text(size = 7))
ggsave(file.path(OUT, "qb_comeback_rate_20.png"), p2, width = 8, height = 9, dpi = 150)
