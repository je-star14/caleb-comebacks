source(file.path("..", "..", "R", "features.R"))

# A tiny two-play game: home team BUF v away CHI, CHI wins (result < 0).
toy_pbp <- function() {
  data.table(game_id = "g1", play_id = c(1, 2, 3),
             home_team = "BUF", away_team = "CHI",
             posteam = c("CHI", "BUF", NA), game_seconds_remaining = c(100, 50, 0),
             result = -3, vegas_home_wp = c(0.8, 0.6, NA), vegas_wpa = c(-0.2, 0.1, 0.05))
}

test_that("team_perspective gives each team its own WP and signed WPA, drops NA WP", {
  tp <- team_perspective(toy_pbp())
  expect_equal(nrow(tp), 4)
  chi <- tp[team == "CHI"]
  expect_equal(chi$team_wp, c(0.2, 0.4))
  expect_equal(chi$team_win, c(1L, 1L))
  # CHI has the ball on play 1: WPA -0.2 is CHI's; BUF has it on play 2: CHI gets -0.1
  expect_equal(chi$team_wpa, c(-0.2, -0.1))
  expect_equal(tp[team == "BUF"]$team_wpa, c(0.2, 0.1))
  expect_true(all(tp[team == "BUF"]$team_win == 0L))
  # WP change to the next play, then to the final result: CHI 0.2 -> 0.4 -> 1 (win)
  expect_equal(chi$team_dwp, c(0.2, 0.6))
  expect_equal(sum(chi$team_dwp), 1 - chi$team_wp[1])
})

test_that("team_dwp ends a tied game at 0.5", {
  p <- toy_pbp()[, result := 0]
  tp <- team_perspective(p)
  expect_equal(tp[team == "BUF"]$team_dwp, c(-0.2, -0.1))
})

test_that("team_perspective orders by play_id, not by the clock (OT restarts it)", {
  p <- data.table(game_id = "g", play_id = c(30, 10, 20), home_team = "A", away_team = "B",
                  posteam = "A", game_seconds_remaining = c(590, 5, 0),  # 30 is an OT play
                  result = 3, vegas_home_wp = c(0.7, 0.5, 0.6), vegas_wpa = 0)
  expect_equal(team_perspective(p)[team == "A"]$play_id, c(10, 20, 30))
})

test_that("game_elapsed places overtime after regulation", {
  expect_equal(game_elapsed(c(1, 4, 5, 5), c(3600, 0, 600, 0)), c(0, 3600, 3600, 4200))
  expect_equal(game_elapsed(c(5, 6), c(900, 450), ot_len = 900), c(3600, 4950))
})

test_that("team_perspective drops rows with no posteam so a timeout cannot take a snap's WP change", {
  # Snap 2 (BUF ball) moves CHI from 0.4 to 0.7, but the move only shows on the timeout row 3.
  p <- data.table(game_id = "g1", play_id = 1:4, home_team = "BUF", away_team = "CHI",
                  posteam = c("CHI", "BUF", NA, "CHI"), game_seconds_remaining = c(100, 50, 50, 10),
                  result = -3, vegas_home_wp = c(0.8, 0.6, 0.6, 0.3), vegas_wpa = 0)
  chi <- team_perspective(p)[team == "CHI"]
  expect_equal(chi$play_id, c(1, 2, 4))
  expect_equal(chi$team_dwp, c(0.2, 0.3, 0.3))
})

test_that("comeback_summary finds the minimum and the first crossing of each threshold", {
  s <- comeback_summary(team_wp = c(0.5, 0.25, 0.08, 0.15, 0.9),
                        game_seconds_remaining = c(3600, 2000, 600, 300, 0),
                        play_id = 1:5)
  expect_equal(s$min_wp, 0.08)
  expect_equal(s$min_play_id, 3)
  expect_equal(s$min_secs, 600)
  expect_equal(s$cross_wp_30, 0.25)   # first play below 30%
  expect_equal(s$cross_wp_20, 0.08)   # jumped straight past 20% to 8%
  expect_equal(s$cross_wp_10, 0.08)
})

test_that("comeback_summary returns NA crossings when WP never falls that low, and handles all-NA", {
  s <- comeback_summary(c(0.6, 0.35, NA), c(10, 5, 0), 1:3)
  expect_true(is.na(s$cross_wp_30))
  expect_equal(s$min_wp, 0.35)
  e <- comeback_summary(c(NA_real_, NA_real_), c(1, 0), 1:2)
  expect_true(is.na(e$min_wp)); expect_true(is.na(e$cross_wp_10))
})

test_that("comeback_summary takes the first of tied minima", {
  s <- comeback_summary(c(0.4, 0.1, 0.1, 0.5), 4:1, c(11, 12, 13, 14))
  expect_equal(s$min_play_id, 12)
})

test_that("comeback_qb credits most dropbacks after the minimum, else the whole game", {
  qb <- c("A", "A", "A", "B", "B", NA)
  db <- c(1, 1, 1, 1, 1, 1)
  after <- c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  expect_equal(comeback_qb(qb, db, after), "B")
  expect_equal(comeback_qb(qb, db, rep(FALSE, 6)), "A")         # fallback to game
  expect_true(is.na(comeback_qb(c(NA, ""), c(1, 1), c(TRUE, TRUE))))
  expect_equal(comeback_qb(c("A", "B"), c(1, 1), c(TRUE, TRUE)), "A")   # tie: first seen
  expect_equal(comeback_qb(c("A", "B", "B"), c(1, 0, 0), c(TRUE, TRUE, TRUE)), "A") # non-dropbacks ignored
})

test_that("late_drive_flags: one- or two-score Q4/OT opportunities, go-ahead and game-winning drives", {
  f <- late_drive_flags(start_qtr   = c(4, 4, 3, 5, 4, 4, 4),
                        start_diff  = c(-3, 0, -3, -7, -17, 3, -7),
                        end_diff    = c(4, 3, 4, -1, -2, 10, 1),
                        drive_result = c("Touchdown", "Field goal", "Touchdown", "Touchdown",
                                         "Touchdown", "Touchdown", "Touchdown"),
                        team_win    = c(1, 0, 1, 1, 1, 1, 1))
  expect_equal(f$late_opp, c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(f$go_ahead, c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(f$gwd, c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))
})

test_that("late_drive_flags does not count a score that only ties, nor a non-scoring drive", {
  f <- late_drive_flags(4, -3, 0, "Field goal", 1)
  expect_false(f$go_ahead)
  g <- late_drive_flags(4, -3, 4, "Punt", 1)   # lead from a defensive score, not this drive
  expect_false(g$go_ahead)
  h <- late_drive_flags(NA, -3, 4, "Touchdown", 1)
  expect_false(h$late_opp)
})

test_that("is_late_trailing needs Q4/OT, a deficit of up to 16 and a dropback", {
  expect_equal(is_late_trailing(qtr = c(4, 4, 3, 5, 4, 4, 4),
                                score_differential = c(-1, -16, -3, -4, 0, -17, -3),
                                qb_dropback = c(1, 1, 1, 1, 1, 1, 0)),
               c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE))
})

test_that("swing_source splits credit between QB, other offense, defense and special teams", {
  s <- swing_source(has_ball = c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE),
                    special_teams_play = c(0, 0, 0, 0, 1, 0),
                    qb_dropback = c(1, 0, 1, 0, 0, 0),
                    play_qb_id = c("Q", "R", "X", NA, NA, NA),
                    credited_qb = "Q",
                    posteam = c("CHI", "CHI", "CHI", "GB", "CHI", NA))
  expect_equal(s, c("qb_dropbacks", "other_offense", "other_offense", "defense",
                    "special_teams", "other"))
})

test_that("swing_source counts a field goal as special teams even without the flag", {
  s <- swing_source(has_ball = c(FALSE, FALSE), special_teams_play = c(0, NA),
                    qb_dropback = c(0, 0), play_qb_id = NA, credited_qb = "Q",
                    posteam = c("LV", "LV"), play_type = c("field_goal", "pass"))
  expect_equal(s, c("special_teams", "defense"))
})

test_that("fit_beta_binom recovers a known mean and a large prior when there is no spread", {
  set.seed(42)
  n <- rep(40, 300)
  k <- rbinom(300, n, 0.25)            # pure binomial: no between-group variance
  f <- fit_beta_binom(k, n, max_strength = 1e4)
  expect_equal(f$mean, 0.25, tolerance = 0.01)
  expect_gt(f$strength, 200)
  # Real spread: group rates drawn from Beta(5, 15) (strength 20)
  p <- rbeta(2000, 5, 15)
  k2 <- rbinom(2000, 50, p)
  f2 <- fit_beta_binom(k2, rep(50, 2000))
  expect_equal(f2$strength, 20, tolerance = 4)
  expect_error(fit_beta_binom(integer(0), integer(0)))
})

test_that("eb_binom shrinks toward the prior mean and gives a sensible interval", {
  e <- eb_binom(k = c(3, 0), n = c(3, 0), alpha = 2, beta = 8)
  expect_equal(e$est, c(5 / 13, 0.2))
  expect_true(all(e$lo < e$est & e$est < e$hi))
})

test_that("eb_normal: no between-group variance means full shrinkage; big tau means little", {
  e <- eb_normal(x = c(0.1, -0.1), se = c(1, 1))
  expect_equal(e$tau, 0)
  expect_equal(e$est, c(0, 0))
  e2 <- eb_normal(x = c(-10, 0, 10), se = c(0.1, 0.1, 0.1))
  expect_gt(min(e2$weight), 0.99)
  e3 <- eb_normal(x = c(1, 2, NA), se = c(1, 1, 1))
  expect_true(is.na(e3$est[3]))
})

test_that("boot_ratio is reproducible and brackets the point estimate", {
  num <- c(1, 0, 1, 1, 0, 0, 1, 0)
  den <- rep(1, 8)
  a <- boot_ratio(num, den, B = 500, seed = 7)
  b <- boot_ratio(num, den, B = 500, seed = 7)
  expect_identical(a$draws, b$draws)
  expect_true(a$lo <= 0.5 && a$hi >= 0.5)
  expect_true(is.na(boot_ratio(numeric(0), numeric(0))$lo))
})

test_that("win_count_dist matches hand-checked and binomial cases", {
  expect_equal(win_count_dist(c(0.5, 0.5)), c(0.25, 0.5, 0.25))
  expect_equal(win_count_dist(c(0.2, 0.6)), c(0.8 * 0.4, 0.2 * 0.4 + 0.8 * 0.6, 0.2 * 0.6))
  expect_equal(win_count_dist(rep(0.3, 5)), dbinom(0:5, 5, 0.3))
  expect_equal(win_count_dist(numeric(0)), 1)
  expect_equal(sum(win_count_dist(runif(20))), 1)
})

test_that("prob_at_least gives tail probabilities and handles the edges", {
  expect_equal(prob_at_least(c(0.5, 0.5), 1), 0.75)
  expect_equal(prob_at_least(c(0.5, 0.5), 2), 0.25)
  expect_equal(prob_at_least(c(0.5, 0.5), 0), 1)
  expect_equal(prob_at_least(c(0.5, 0.5), 3), 0)
  expect_equal(prob_at_least(rep(0.2, 10), 4), 1 - pbinom(3, 10, 0.2))
})

test_that("split_half alternates by date order and spearman_brown steps up", {
  expect_equal(split_half(c(30, 10, 20, 40)), c("A", "A", "B", "B"))
  expect_equal(spearman_brown(0.5), 2 / 3)
  expect_equal(spearman_brown(0), 0)
})

test_that("late deficit cap is adjustable: 8, 16 or no cap", {
  sd <- c(-1, -8, -9, -14, -16, -17, -30)
  expect_equal(is_late_trailing(rep(4, 7), sd, rep(1, 7), max_deficit = 8),
               c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(is_late_trailing(rep(4, 7), sd, rep(1, 7)),
               c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(is_late_trailing(rep(4, 7), sd, rep(1, 7), max_deficit = Inf), rep(TRUE, 7))
  d <- late_drive_flags(rep(4, 3), c(-9, -16, -17), c(1, 1, 1), rep("Touchdown", 3), c(1, 1, 1))
  expect_equal(d$late_opp, c(TRUE, TRUE, FALSE))
  expect_equal(late_drive_flags(4, -9, 1, "Touchdown", 1, max_deficit = 8)$late_opp, FALSE)
})
