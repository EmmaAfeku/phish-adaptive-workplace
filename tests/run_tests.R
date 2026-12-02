# Run all tests from the project folder: Rscript tests/run_tests.R
suppressPackageStartupMessages(library(testthat))
source("04_analysis/settings.R"); source("04_analysis/functions.R")
res <- test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
