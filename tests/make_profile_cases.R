# make_profile_cases.R: writes 3000 random answer patterns with the profile R computes for each.
# Run: Rscript tests/make_profile_cases.R   (uses the real codebook if present, else REHEARSAL)
# Then: python3 tests/check_form_logic.py 02_instrument/branded/<form>.xlsx tests/profile_cases.csv <codebook>
source("04_analysis/settings.R"); source("04_analysis/functions.R")
cb_path <- if (file.exists(SETTINGS$paths$codebook_real)) SETTINGS$paths$codebook_real else SETTINGS$paths$codebook_rehears
cb <- read.csv(cb_path, stringsAsFactors = FALSE); set.seed(SETTINGS$seed); n <- 3000
R <- matrix(sample(c("phishing", "legitimate"), n * nrow(cb), TRUE, prob = c(0.6, 0.4)), n, nrow(cb),
            dimnames = list(NULL, paste0("resp_", cb$email_id)))
X <- data.frame(form_order = sample(c("A_first", "B_first"), n, TRUE), R, check.names = FALSE, stringsAsFactors = FALSE)
X$profile_key <- vapply(seq_len(n), function(i) recompute_profile(X[i, ], cb, SETTINGS$design$cue_categories,
                                                                   SETTINGS$design$top_k_missed), "")
write.csv(X, "tests/profile_cases.csv", row.names = FALSE)
say("Wrote tests/profile_cases.csv: ", n, " patterns, ", length(unique(X$profile_key)), " distinct profiles. Codebook: ", cb_path)
