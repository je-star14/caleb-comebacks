cfg_file <- file.path("..", "..", "config.yml")

load_constants <- function() {
  old <- setwd(file.path("..", ".."))
  on.exit(setwd(old))
  env <- new.env()
  sys.source(file.path("R", "config.R"), envir = env)
  env
}

test_that("config.yml loads and has every setting the scripts use", {
  cfg <- config::get(file = cfg_file)
  expect_true(all(c("seasons", "window", "wp_thresholds", "comeback_low_wp", "bootstrap_reps",
                    "min_rank_opportunities", "min_dropbacks_chart", "bayes", "paths") %in% names(cfg)))
  expect_true(all(c("min_rank_dropbacks", "chains", "iter", "warmup", "seed") %in% names(cfg$bayes)))
  expect_true(all(c("raw", "processed", "outputs") %in% names(cfg$paths)))
})

test_that("config.yml values are in sensible ranges", {
  cfg <- config::get(file = cfg_file)
  expect_lte(cfg$seasons$first, cfg$seasons$last)
  expect_true(all(unlist(cfg$window) %in% cfg$seasons$first:cfg$seasons$last))
  thr <- unlist(cfg$wp_thresholds)
  expect_true(all(thr > 0 & thr < 1))
  expect_false(is.unsorted(thr))
  expect_true(cfg$comeback_low_wp %in% thr)
  expect_gt(cfg$bayes$iter, cfg$bayes$warmup)
})

test_that("R/config.R builds the constants the scripts use", {
  env <- load_constants()
  expect_equal(env$SEASONS, 2016:2026)
  expect_equal(env$WINDOW, 2025:2026)
  expect_equal(env$THR, c(0.1, 0.2, 0.3))
  expect_equal(c(env$LOW, env$B, env$MIN_RANK_CHANCES, env$MIN_DB), c(0.3, 1000, 5, 30))
  expect_equal(basename(env$PBP_FILE), "pbp_2016_2026.rds")
})
