# Run the whole pipeline from the project root: Rscript R/run_all.R
# Skips the download if data/raw/pbp_2016_2026.rds already exists (delete it to refresh).

steps <- c("fetch_data.R", "01_build.R", "02_comebacks.R", "03_repeatability.R",
           "04_attribution.R", "05_bears_charts.R", "06_headline_charts.R")
if (file.exists(file.path("data", "raw", "pbp_2016_2026.rds"))) steps <- steps[-1]
for (s in steps) {
  cat("\n==== ", s, " ====\n")
  t0 <- Sys.time()
  status <- system2(file.path(R.home("bin"), "Rscript"), file.path("R", s))
  if (status != 0) stop(s, " failed")
  cat(s, "took", round(difftime(Sys.time(), t0, units = "secs")), "s\n")
}
cat("\n==== tests ====\n")
testthat::test_dir(file.path("tests", "testthat"), stop_on_failure = TRUE)
