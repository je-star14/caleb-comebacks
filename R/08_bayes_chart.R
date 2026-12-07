# Chart for the full Bayesian late-trailing model (R/07_bayes_late.R): top 15 QBs by estimated win
# probability added per dropback when trailing late, 2025-26, best estimate and 90% credible interval.
# Output: outputs/bayes_late_wpa.png

suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
COL_CALEB <- "#257de0"; COL_LEAGUE <- "#9a9a9a"; COL_TEXT <- "#191919"
theme_proj <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#ececec", linewidth = 0.3),
          plot.title = element_text(face = "bold", colour = COL_TEXT),
          plot.subtitle = element_text(colour = "#666666"),
          plot.caption = element_text(colour = "#666666", hjust = 0),
          axis.text = element_text(colour = "#666666"),
          plot.background = element_rect(fill = "white", colour = NA),
          plot.title.position = "plot", plot.caption.position = "plot")
}

q <- fread(file.path("outputs", "bayes_late_qbs.csv"))[metric %like% "^WPA"][order(rank_qb_only)][1:15]
q[, `:=`(est = 100 * qb_only, lo = 100 * qb_only_lo, hi = 100 * qb_only_hi, is_caleb = qb_name == "C.Williams")]
q[, lab := sprintf("%d. %s", rank_qb_only, qb_name)]
q[, lab := factor(lab, levels = rev(lab))]
n_qb <- fread(file.path("outputs", "bayes_late_qbs.csv"))[metric %like% "^WPA", .N]
cal <- q[is_caleb == TRUE]

g <- ggplot(q, aes(x = est, y = lab, colour = is_caleb)) +
  geom_vline(xintercept = 0, colour = "#bbbbbb", linewidth = 0.5) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, orientation = "y", linewidth = 1.1) +
  geom_point(size = 3) +
  geom_text(data = cal, aes(x = hi, label = sprintf("  %.0f%% chance he's truly top 5", 100 * p_top5)),
            hjust = 0, size = 3.5, fontface = "bold", colour = COL_CALEB) +
  scale_colour_manual(values = c(`FALSE` = COL_LEAGUE, `TRUE` = COL_CALEB), guide = "none") +
  scale_x_continuous(labels = function(x) sprintf("%+.1f", x)) +
  coord_cartesian(clip = "off") +
  labs(title = "Count every season since 2016, and Caleb is 5th, not 1st",
       subtitle = paste0("Win probability added per dropback (percentage points) when trailing late, 2025-26. Top 15 of ", n_qb,
                         " QBs.\nDot = best estimate. Line = 90% range. The model uses each QB's whole career, so long track records count."),
       x = "Win probability added per dropback (percentage points)", y = NULL,
       caption = paste0("Bayesian hierarchical model (Stan via brms) on 32,709 late dropbacks, 2016-2026 through week 12: QB, QB-season, ",
                        "team-season and season levels.\nTrailing late = 4th quarter or overtime, down 1 to 16. QBs with 30+ such dropbacks in 2025-26. ",
                        "Win probability: nflfastR. Data: nflverse.")) +
  theme_proj() + theme(axis.text.y = element_text(size = 11, colour = COL_TEXT), panel.grid.major.y = element_blank())
ggsave(file.path("outputs", "bayes_late_wpa.png"), g, width = 10, height = 6.4, dpi = 200)
cat("Saved outputs/bayes_late_wpa.png\n")
