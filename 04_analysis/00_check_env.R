# 00_check_env.R: checks R, packages, memory and disk before anything else.
# Run: Rscript 04_analysis/00_check_env.R      Output: a short report on screen.
source("04_analysis/settings.R"); source("04_analysis/functions.R")

say("R version: ", R.version.string)
if (getRversion() < "4.2.0") stop("Please install R 4.2 or later (Appendix A, section A4).", call. = FALSE)

need <- c("lme4", "sandwich", "testthat", "jsonlite", "digest")
optional <- c(httr2 = "library generator (03_library)", brms = "Pairing B Bayesian option",
              writexl = "building the KoboToolbox form")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Missing packages: ", paste(miss, collapse = ", "),
                       ". Run: Rscript -e 'renv::restore()' (Appendix A, section A4).", call. = FALSE)
for (p in need) say("ok  ", p, " ", as.character(packageVersion(p)))
for (p in names(optional))
  say(if (requireNamespace(p, quietly = TRUE)) "ok  " else "--  ", p, " (optional: ", optional[[p]], ")")

mem <- tryCatch(as.numeric(system("awk '/MemTotal/ {print $2}' /proc/meminfo", intern = TRUE)) / 1e6,
                error = function(e) NA)
if (!is.na(mem)) say("RAM: ", round(mem, 1), " GB (4 GB is enough for Pairing A)")
say("Working folder: ", getwd())
if (!file.exists("04_analysis/settings.R"))
  stop("Run scripts from the project folder (the one that holds README.md).", call. = FALSE)
say("Mode: ", SETTINGS$mode, ". Next: Rscript 04_analysis/01_rehearsal_data.R")
