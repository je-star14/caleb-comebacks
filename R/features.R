# Feature code for the Caleb Williams comeback project. Pure functions, imported by the
# analysis scripts and by tests/testthat. Nothing in here reads or writes files.

suppressPackageStartupMessages(library(data.table))

PBP_COLS <- c(
  "game_id", "play_id", "season", "season_type", "week", "game_date", "home_team", "away_team",
  "posteam", "defteam", "qtr", "game_seconds_remaining", "score_differential",
  "score_differential_post", "home_score", "away_score", "result", "play_type", "desc",
  "wp", "wpa", "vegas_wp", "vegas_wpa", "home_wp", "vegas_home_wp", "home_wp_post",
  "epa", "qb_epa", "qb_dropback", "qb_scramble", "id", "name", "passer_player_id",
  "passer_player_name", "rusher_player_id", "fixed_drive", "fixed_drive_result",
  "special_teams_play", "spread_line"
)

# --------------------------------------------------------------------------------------------
# Team perspective
# --------------------------------------------------------------------------------------------

#' Expand plays into two rows per play (one per team), with WP and WPA from that team's side.
#' `home_wp_col` is the home-team WP column to use (vegas_home_wp or home_wp), `wpa_col` the
#' matching posteam WPA column (vegas_wpa or wpa). Rows with NA WP are dropped.
#' team_wpa: posteam WPA if the team has the ball, minus it otherwise (special teams included).
team_perspective <- function(pbp, home_wp_col = "vegas_home_wp", wpa_col = "vegas_wpa") {
  p <- as.data.table(pbp)
  # Rows with no posteam (timeouts, end of quarter, END GAME) carry no football action, and in
  # nflfastR the WP move from the previous snap often only shows up on them, which would credit a
  # run or a walk-off field goal to a timeout. Dropping them gives each snap its own WP change.
  p <- p[!is.na(get(home_wp_col)) & !is.na(posteam) & posteam != ""]
  home <- copy(p)[, `:=`(team = home_team, opp = away_team, team_wp = get(home_wp_col),
                         team_win = as.integer(result > 0), is_home = TRUE)]
  away <- copy(p)[, `:=`(team = away_team, opp = home_team, team_wp = 1 - get(home_wp_col),
                         team_win = as.integer(result < 0), is_home = FALSE)]
  out <- rbind(home, away)
  out[, has_ball := !is.na(posteam) & posteam == team]
  wpa <- out[[wpa_col]]
  out[, team_wpa := fifelse(is.na(wpa) | is.na(posteam), 0, fifelse(has_ball, wpa, -wpa))]
  # play_id rises through a game; the clock does not (it restarts in overtime).
  setorder(out, game_id, team, play_id)
  # team_dwp: change in the team's WP from this play to the next, and to the final result
  # (win 1, tie 0.5, loss 0) after the last play. Sums exactly to final - starting WP, which the
  # published WPA columns do not quite do, so it is the version used to share out a swing.
  out[, team_dwp := c(team_wp[-1], fifelse(is.na(team_win[.N]), NA_real_,
                                           fifelse(result[.N] == 0, 0.5, team_win[.N]))) - team_wp,
      by = .(game_id, team)]
  out[]
}

#' Seconds elapsed since kick-off. game_seconds_remaining restarts in overtime, so OT plays are
#' placed after 3600 using the OT period length (600 s in the regular season from 2017,
#' 900 s in the playoffs and in 2016).
game_elapsed <- function(qtr, game_seconds_remaining, ot_len = 600) {
  ot_len <- rep_len(ot_len, length(qtr))
  fifelse(qtr <= 4, 3600 - game_seconds_remaining,
          3600 + (qtr - 5) * ot_len + (ot_len - pmin(game_seconds_remaining, ot_len)))
}

# --------------------------------------------------------------------------------------------
# Comeback opportunities
# --------------------------------------------------------------------------------------------

#' For one team-game: minimum WP, when it happened, and the WP at the first play where WP fell
#' below each threshold (NA if it never did). Under a calibrated WP model the chance of winning
#' from the first crossing equals the WP at that moment (optional stopping), so wp_at_cross is
#' the expected comeback rate for that opportunity.
#' Input: team-perspective rows for ONE team-game, in play order.
comeback_summary <- function(team_wp, game_seconds_remaining, play_id, thresholds = c(0.1, 0.2, 0.3)) {
  ok <- !is.na(team_wp)
  if (!any(ok)) {
    base <- list(min_wp = NA_real_, min_play_id = NA_real_, min_secs = NA_real_)
    cross <- setNames(as.list(rep(NA_real_, length(thresholds))), paste0("cross_wp_", thresholds * 100))
    return(c(base, cross))
  }
  wp <- team_wp[ok]; secs <- game_seconds_remaining[ok]; pid <- play_id[ok]
  i <- which.min(wp)                        # first occurrence of the minimum
  base <- list(min_wp = wp[i], min_play_id = pid[i], min_secs = secs[i])
  cross <- lapply(thresholds, function(t) {
    j <- which(wp < t)
    if (length(j)) wp[j[1]] else NA_real_
  })
  names(cross) <- paste0("cross_wp_", thresholds * 100)
  c(base, cross)
}

#' The QB credited with a team-game's comeback: most dropbacks from the minimum-WP play onwards,
#' falling back to most dropbacks in the whole game. Ties broken by first appearance.
#' Returns NA if the team had no dropbacks with a named player.
comeback_qb <- function(qb_id, is_dropback, after_min) {
  db <- !is.na(is_dropback) & is_dropback == 1 & !is.na(qb_id) & qb_id != ""
  pick <- function(mask) {
    ids <- qb_id[mask]
    if (!length(ids)) return(NA_character_)
    tab <- table(factor(ids, levels = unique(ids)))
    names(tab)[which.max(tab)]
  }
  q <- pick(db & after_min)
  if (is.na(q)) q <- pick(db)
  q
}

# --------------------------------------------------------------------------------------------
# Late drives
# --------------------------------------------------------------------------------------------

#' Classify a drive. A 4th-quarter / overtime opportunity is a drive that starts in Q4 or OT with
#' the offense tied or trailing by up to `max_deficit` points (default 16: one or two scores). It is
#' go-ahead if it ends in a TD or FG that leaves the offense ahead (score differential after the
#' drive's last play > 0). A game-winning drive is a go-ahead drive in a game the offense went on to win.
late_drive_flags <- function(start_qtr, start_diff, end_diff, drive_result, team_win, max_deficit = 16) {
  opp <- !is.na(start_qtr) & start_qtr >= 4 & !is.na(start_diff) & start_diff <= 0 &
    start_diff >= -max_deficit
  scored <- !is.na(drive_result) & drive_result %in% c("Touchdown", "Field goal")
  go_ahead <- opp & scored & !is.na(end_diff) & end_diff > 0
  data.table(late_opp = opp, go_ahead = go_ahead,
             gwd = go_ahead & !is.na(team_win) & team_win == 1)
}

#' Late-and-trailing dropback: Q4 or OT, offense behind by 1 to `max_deficit` points
#' (default 16: one or two scores). Use Inf for no cap.
is_late_trailing <- function(qtr, score_differential, qb_dropback, max_deficit = 16) {
  !is.na(qtr) & qtr >= 4 & !is.na(score_differential) & score_differential < 0 &
    score_differential >= -max_deficit & !is.na(qb_dropback) & qb_dropback == 1
}

# --------------------------------------------------------------------------------------------
# WP swing attribution
# --------------------------------------------------------------------------------------------

#' Label each play by who should get credit for the team's WPA:
#' "special_teams", "qb_dropbacks" (team has ball, dropback by the credited QB),
#' "other_offense" (team has ball, anything else: designed runs, other passers),
#' "defense" (opponent has the ball: stops, takeaways, opponent mistakes), "other" (no posteam).
swing_source <- function(has_ball, special_teams_play, qb_dropback, play_qb_id, credited_qb,
                         posteam, play_type = NA_character_) {
  # special_teams_play is not always set (e.g. some blocked field goals), so play_type counts too.
  st <- (!is.na(special_teams_play) & special_teams_play == 1) |
    (!is.na(play_type) & play_type %in% c("field_goal", "punt", "kickoff", "extra_point"))
  db <- !is.na(qb_dropback) & qb_dropback == 1 & !is.na(play_qb_id) & play_qb_id == credited_qb
  out <- rep("other", length(has_ball))
  hp <- !is.na(posteam) & posteam != ""
  out[hp & has_ball] <- "other_offense"
  out[hp & has_ball & db] <- "qb_dropbacks"
  out[hp & !has_ball] <- "defense"
  out[st] <- "special_teams"
  out
}

# --------------------------------------------------------------------------------------------
# Shrinkage and uncertainty
# --------------------------------------------------------------------------------------------

#' Fit a beta-binomial prior by maximum likelihood to successes k out of n (n > 0).
#' Returns alpha, beta, mean and prior strength (alpha + beta, in pseudo-opportunities).
#' If the data show no extra-binomial spread, the prior strength hits the upper bound,
#' which means "shrink almost everyone to the mean".
fit_beta_binom <- function(k, n, max_strength = 1e4) {
  keep <- !is.na(k) & !is.na(n) & n > 0
  k <- k[keep]; n <- n[keep]
  if (!length(k)) stop("no data")
  m0 <- sum(k) / sum(n)
  m0 <- min(max(m0, 1e-4), 1 - 1e-4)
  nll <- function(par) {
    mu <- plogis(par[1]); s <- exp(par[2])
    a <- mu * s; b <- (1 - mu) * s
    -sum(lbeta(k + a, n - k + b) - lbeta(a, b))
  }
  fit <- optim(c(qlogis(m0), log(20)), nll, method = "L-BFGS-B",
               lower = c(-10, log(0.5)), upper = c(10, log(max_strength)))
  mu <- plogis(fit$par[1]); s <- exp(fit$par[2])
  list(alpha = mu * s, beta = (1 - mu) * s, mean = mu, strength = s,
       at_bound = s > max_strength * 0.99)
}

#' Posterior mean and equal-tailed interval for k of n under a Beta(alpha, beta) prior.
eb_binom <- function(k, n, alpha, beta, level = 0.9) {
  a <- alpha + k; b <- beta + n - k
  lo <- (1 - level) / 2
  data.table(est = a / (a + b), lo = qbeta(lo, a, b), hi = qbeta(1 - lo, a, b))
}

#' Normal-normal empirical Bayes for group means (e.g. WPA per dropback).
#' x = group means, se = their standard errors. tau^2 by method of moments, floored at 0.
#' Returns shrunk means, the shrinkage weight (0 = all prior, 1 = no shrinkage), tau and mu.
eb_normal <- function(x, se) {
  ok <- !is.na(x) & !is.na(se) & se > 0
  w0 <- 1 / se[ok]^2
  mu <- sum(w0 * x[ok]) / sum(w0)
  tau2 <- max(0, var(x[ok]) - mean(se[ok]^2))
  b <- tau2 / (tau2 + se^2)
  b[!ok] <- NA_real_
  list(est = mu + b * (x - mu), weight = b, tau = sqrt(tau2), mu = mu)
}

#' Game-level (cluster) bootstrap of a ratio sum(num) / sum(den), where each element is one game.
#' Returns the percentile interval and the bootstrap draws.
boot_ratio <- function(num, den, B = 2000, level = 0.9, seed = 1) {
  set.seed(seed)
  n <- length(num)
  if (n == 0) return(list(lo = NA_real_, hi = NA_real_, draws = numeric(0)))
  draws <- replicate(B, {
    i <- sample.int(n, n, replace = TRUE)
    d <- sum(den[i])
    if (d == 0) NA_real_ else sum(num[i]) / d
  })
  q <- quantile(draws, c((1 - level) / 2, 1 - (1 - level) / 2), na.rm = TRUE, names = FALSE)
  list(lo = q[1], hi = q[2], draws = draws)
}

#' Odd / even split of a player's games by date order, for split-half reliability.
split_half <- function(game_order) {
  r <- frank(game_order, ties.method = "first")
  fifelse(r %% 2 == 1, "A", "B")
}

#' Distribution of the number of wins when game i is won with probability p[i] (Poisson-binomial),
#' by dynamic programming. Returns P(0 wins), ..., P(n wins).
#' Example: p = c(0.5, 0.5) gives 0.25, 0.5, 0.25.
win_count_dist <- function(p) {
  d <- 1
  for (pi in p) d <- c(d * (1 - pi), 0) + c(0, d * pi)
  d
}

#' Chance of k or more wins from games with win probabilities p: how unlikely a comeback record is
#' for a QB who only matches the model's expectation in each spot.
prob_at_least <- function(p, k) {
  d <- win_count_dist(p)
  if (k <= 0) return(1)
  if (k > length(p)) return(0)
  sum(d[(k + 1):length(d)])
}

#' Spearman-Brown: reliability of the full sample from a split-half correlation.
spearman_brown <- function(r) 2 * r / (1 + r)
