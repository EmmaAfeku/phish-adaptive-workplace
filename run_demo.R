# run_demo.R: runs the whole pipeline on REHEARSAL data, one script after another.
# Run from the project folder. In the RStudio Console: source("run_demo.R")   In a terminal: Rscript run_demo.R
# To include the baseline rebuild, point BASELINE_DIR at the unzipped figshare package first
# (Appendix A, section A7). Without it, step 08 explains how to get the data and is skipped.
Sys.setenv(RUN_MODE = "rehearsal")
steps <- c("00_check_env", "01_rehearsal_data", "02_import_clean", "03_screening", "04_measurement",
           "05_structural", "06_options", "07_figures", "08_rebuild_baseline", "09_cost_table")
t0 <- Sys.time(); log <- data.frame(step = steps, seconds = NA_real_, status = NA_character_)
for (i in seq_along(steps)) {
  cat("\n================ ", steps[i], " ================\n", sep = "")
  s <- Sys.time()
  code <- system2(file.path(R.home("bin"), "Rscript"), file.path("04_analysis", paste0(steps[i], ".R")))
  log$seconds[i] <- round(as.numeric(difftime(Sys.time(), s, units = "secs")), 1)
  log$status[i] <- if (code == 0) "ok" else "FAILED"
  if (code != 0) { print(log); stop("Step ", steps[i], " failed. Read the message above and Appendix A, section A16.", call. = FALSE) }
}
cat("\nDemo finished in", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2), "minutes.\n")
print(log, row.names = FALSE)
cat("All tables and figures from this run carry REHEARSAL in their names. They are not results.\n")
cat("Delete 03_data/rehearsal and 05_results/*/REHEARSAL_* before your real run.\n")
