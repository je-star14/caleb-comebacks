# Shared set-up for the analysis scripts: data, Caleb's id, chart theme, and the rank bootstrap.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})
source(file.path("R", "features.R"))

OUT <- "outputs"
dir.create(OUT, showWarnings = FALSE)
WINDOW <- 2025:2026
THR <- c(0.1, 0.2, 0.3)
B <- 1000

team_games <- readRDS(file.path("data", "processed", "team_games.rds"))
drives <- readRDS(file.path("data", "processed", "drives.rds"))
dropbacks <- readRDS(file.path("data", "processed", "dropbacks.rds"))
qb_names <- readRDS(file.path("data", "processed", "qb_names.rds"))

# Caleb Williams: the QB with most Bears dropbacks in 2025-26.
CALEB <- dropbacks[team == "CHI" & season %in% WINDOW, .N, by = qb_id][order(-N)]$qb_id[1]
stopifnot(qb_names[qb_id == CALEB]$qb_name == "C.Williams")

qb_label <- function(id) qb_names$qb_name[match(id, qb_names$qb_id)]

# Palette (dataviz reference instance): blue = Caleb / Bears, orange = second series, grey = league.
COL_CALEB <- "#257de0"; COL_ALT <- "#f47230"; COL_LEAGUE <- "#9a9a9a"; COL_TEXT <- "#191919"
theme_proj <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#ececec", linewidth = 0.3),
          plot.title = element_text(face = "bold", colour = COL_TEXT),
          plot.subtitle = element_text(colour = "#666666"),
          plot.caption = element_text(colour = "#666666", hjust = 0),
          axis.text = element_text(colour = "#666666"),
          plot.background = element_rect(fill = "white", colour = NA))
}

#' Game-level rank bootstrap. `dt` has one row per QB-game with qb, num, den.
#' `estimate` maps per-QB (k, n) sums to a per-QB estimate. Each replicate resamples every QB's
#' games with replacement and re-estimates with the prior held fixed.
#' Returns, for `target`, the rank (1 = best) in each replicate, ranking higher = better.
rank_boot <- function(dt, estimate, target, B = 1000, seed = 2026, higher_better = TRUE) {
  set.seed(seed)
  dt <- dt[order(qb)]
  grp <- split(seq_len(nrow(dt)), dt$qb)
  qbs <- names(grp)
  sapply(seq_len(B), function(b) {
    idx <- unlist(lapply(grp, function(g) g[sample.int(length(g), length(g), TRUE)]), use.names = FALSE)
    d <- dt[idx]
    s <- d[, .(k = sum(num), n = sum(den)), by = qb]
    s[, est := estimate(k, n)]
    r <- frank(if (higher_better) -s$est else s$est, ties.method = "min")
    r[s$qb == target]
  })
}

fmt_pct <- function(x, d = 0) sprintf(paste0("%.", d, "f%%"), 100 * x)
