# Full Bayesian hierarchical version of the late-trailing QB ranking (late_scatter.png).
#
# The current method (R/02_comebacks.R) is empirical Bayes: it estimates how much QBs truly differ
# (tau) once, by method of moments on QB-season averages, then treats tau as known and shrinks each
# QB's 2025-26 average towards the league. Here every dropback goes into one model and the spreads
# are estimated together with the effects, with their uncertainty carried through:
#
#   y ~ 1 + (1 | QB) + (1 | QB-season) + (1 | team-season) + (1 | season)
#
#   QB          the QB's lasting level when trailing late
#   QB-season   how far he moves from that level in a given season
#   team-season the rest of the offense that year (line, receivers, play calls)
#   season      league-wide drift
#
# Fitted with Stan via brms + cmdstanr (NUTS, 4 chains x 2 threads, within-chain parallelism) on every
# late-trailing dropback 2016-2026. Priors: brms defaults (Student-t on the intercept and SDs, scaled to the data).
# Two estimates per QB for 2025-26:
#   with team = intercept + QB + QB-season (+ team-season), comparable with the empirical-Bayes number
#   QB only   = intercept + QB + QB-season: the team-season part removed
# Outputs: outputs/bayes_late_variance.csv, outputs/bayes_late_qbs.csv, outputs/bayes_late_summary.csv

source(file.path("R", "analysis_helpers.R"))
suppressPackageStartupMessages(library(brms))
options(brms.backend = "cmdstanr")
if (!requireNamespace("cmdstanr", quietly = TRUE)) stop("cmdstanr is needed: see How to run in the README")
MIN_RANK <- BAYES$min_rank_dropbacks   # config.yml

lt <- dropbacks[late_trailing == TRUE & !is.na(wpa)]
lt[, `:=`(qb_season = paste(qb_id, season, sep = "_"), team_season = paste(team, season, sep = "_"))]
rk <- fread(file.path(OUT, "qb_late_dropback_rankings.csv"))   # empirical-Bayes results, for comparison

fit_metric <- function(col, label) {
  d <- lt[!is.na(get(col))]
  d[, y := get(col)]
  t0 <- Sys.time()
  fit <- brm(y ~ 1 + (1 | qb_id) + (1 | qb_season) + (1 | team_season) + (1 | season), data = d,
             family = gaussian(), chains = BAYES$chains, cores = BAYES$chains, threads = threading(2), iter = BAYES$iter,
             warmup = BAYES$warmup, seed = BAYES$seed, refresh = 0, silent = 2)
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  rh <- rhat(fit); ne <- neff_ratio(fit)
  cat(sprintf("\n%s: %d dropbacks, %.1f min, max Rhat %.3f, min n_eff ratio %.2f\n", label, nrow(d), mins,
              max(rh, na.rm = TRUE), min(ne, na.rm = TRUE)))

  # Spreads (SD) with their uncertainty, next to the empirical-Bayes tau.
  vc <- VarCorr(fit, summary = FALSE)
  sds <- sapply(names(vc), function(g) vc[[g]]$sd[, 1])
  vt <- data.table(metric = label, level = colnames(sds), sd = apply(sds, 2, median),
                   lo = apply(sds, 2, quantile, 0.05), hi = apply(sds, 2, quantile, 0.95))
  vt[, eb_tau_qb_season := rk_tau[[col]]]

  # Effect draws by level.
  re <- ranef(fit, summary = FALSE)
  get_b <- function(g, l) { m0 <- re[[g]][, , "Intercept", drop = TRUE]; j <- match(l, colnames(m0))
                             m <- m0[, pmax(j, 1L), drop = FALSE]; m[, is.na(j)] <- 0; m }
  a <- fixef(fit, summary = FALSE)[, "Intercept"]

  win <- d[season %in% WINDOW, .N, by = .(qb_id, qb_season, team_season)]
  qbs <- win[, .(n = sum(N)), by = qb_id][n >= MIN_RANK, qb_id]
  draws_qb <- sapply(qbs, function(q) {
    w <- win[qb_id == q]; wt <- w$N / sum(w$N)
    a + get_b("qb_id", q)[, 1] + get_b("qb_season", w$qb_season) %*% wt
  })
  draws_team <- sapply(qbs, function(q) { w <- win[qb_id == q]; get_b("team_season", w$team_season) %*% (w$N / sum(w$N)) })
  draws_with <- draws_qb + draws_team
  rank_draws <- t(apply(-draws_qb, 1, rank, ties.method = "min"))
  out <- data.table(metric = label, qb = qbs, qb_name = qb_label(qbs),
                    dropbacks = win[, .(n = sum(N)), by = qb_id][match(qbs, qb_id), n],
                    qb_only = apply(draws_qb, 2, median), qb_only_lo = apply(draws_qb, 2, quantile, 0.05),
                    qb_only_hi = apply(draws_qb, 2, quantile, 0.95),
                    with_team = apply(draws_with, 2, median), team_part = apply(draws_team, 2, median),
                    rank_lo = apply(rank_draws, 2, quantile, 0.05), rank_hi = apply(rank_draws, 2, quantile, 0.95),
                    p_top5 = colMeans(rank_draws <= 5))
  out[, `:=`(rank_qb_only = frank(-qb_only, ties.method = "min"), rank_with_team = frank(-with_team, ties.method = "min"))]
  eb <- rk[metric == paste0("late_trailing_", ifelse(col == "wpa", "wpa", "qb_epa"), "_per_dropback"), .(qb, eb, eb_rank = rank, raw)]
  out <- merge(out, eb, by = "qb", all.x = TRUE)[order(rank_qb_only)]
  list(var = vt, qbs = out, fit = fit)
}

# Empirical-Bayes tau for QB-seasons, recomputed as in R/02_comebacks.R so the spreads can be compared.
rk_tau <- sapply(c(wpa = "wpa", qb_epa = "qb_epa"), function(col) {
  pg <- lt[!is.na(get(col)), .(x = mean(get(col)), n = .N), by = .(qb_id, season)][n >= 20]
  eb_normal(pg$x, sd(lt[[col]], na.rm = TRUE) / sqrt(pg$n))$tau
})

res <- list(wpa = fit_metric("wpa", "WPA per dropback, trailing late"),
            qb_epa = fit_metric("qb_epa", "QB EPA per dropback, trailing late"))
var_tab <- rbindlist(lapply(res, `[[`, "var"))
qb_tab <- rbindlist(lapply(res, `[[`, "qbs"))
summ <- qb_tab[qb == CALEB, .(metric, dropbacks, raw, eb, eb_rank, with_team, rank_with_team, team_part,
                              qb_only, qb_only_lo, qb_only_hi, rank_qb_only, rank_lo, rank_hi, p_top5)]
summ[, of := qb_tab[, .N, by = metric][match(summ$metric, metric), N]]

cat("\nSpreads (SD per dropback, posterior median and 90% interval; eb_tau = empirical-Bayes QB-season spread):\n")
print(var_tab, digits = 3)
cat("\nCaleb Williams 2025-26: empirical Bayes v full Bayesian:\n"); print(summ, digits = 3)
cat("\nTop 10 by QB-only estimate (WPA):\n")
print(qb_tab[metric %like% "^WPA"][1:10, .(rank_qb_only, qb_name, dropbacks, qb_only = round(qb_only, 4),
                                           with_team = round(with_team, 4), eb = round(eb, 4), eb_rank, rank_lo, rank_hi)])
cat("\nRank agreement with empirical Bayes (Spearman):\n")
print(qb_tab[!is.na(eb), .(rho_with_team = cor(with_team, eb, method = "spearman"),
                           rho_qb_only = cor(qb_only, eb, method = "spearman")), by = metric])

fwrite(var_tab, file.path(OUT, "bayes_late_variance.csv"))
fwrite(qb_tab, file.path(OUT, "bayes_late_qbs.csv"))
fwrite(summ, file.path(OUT, "bayes_late_summary.csv"))
