# 02_import_clean.R: reads the KoboToolbox export, applies the consent rule first, checks names
# against the codebook, recomputes each learner's error profile (fidelity check) and builds the
# trial-level file (one row per learner x email).
# Run: Rscript 04_analysis/02_import_clean.R
# Outputs: 03_data/clean/respondents_consented.csv, 03_data/clean/trials_all.csv
# Never edit raw exports by hand. Fix problems here, in code, so every change is recorded.
source("04_analysis/settings.R"); source("04_analysis/functions.R")
cats <- SETTINGS$design$cue_categories

if (!file.exists(SETTINGS$paths$export))
  stop("No export at ", SETTINGS$paths$export, ". In real mode, save the KoboToolbox CSV there ",
       "(Appendix A, section A9). For the demo, run 01_rehearsal_data.R first.", call. = FALSE)
X <- read_export(SETTINGS$paths$export)
cb <- read.csv(SETTINGS$paths$codebook, stringsAsFactors = FALSE)
say("Read ", nrow(X), " export rows and a codebook of ", nrow(cb), " emails.")

# Rule 0: consent first
n0 <- nrow(X)
X <- apply_consent_rule(X, SETTINGS$screening$consent_cols)
say("Consent rule: dropped ", n0 - nrow(X), " rows without all five boxes ticked.")

# Names must match the codebook exactly
need <- c("_uuid", "start", "end", "role", "device", "form_order", "arm", "profile_key", "module_id",
          "train_seconds", "pilot_taken", paste0("resp_", cb$email_id), SETTINGS$screening$attention_cols, paste0("q", 1:6))
miss <- setdiff(need, names(X))
if (length(miss)) stop("Export is missing columns: ", paste(miss, collapse = ", "),
                       ". Rename them in the form, not by hand in the CSV.", call. = FALSE)
if (nrow(cb) != SETTINGS$design$n_emails) stop("Codebook must hold ", SETTINGS$design$n_emails, " emails.", call. = FALSE)
X$id <- X$`_uuid`

# Fidelity: the module served must match the profile recomputed from the pre-test answers
X$profile_recomputed <- vapply(seq_len(nrow(X)), function(i)
  recompute_profile(X[i, ], cb, cats, SETTINGS$design$top_k_missed), "")
X$profile_match <- X$profile_key == X$profile_recomputed
say("Profile fidelity: ", sum(X$profile_match), " of ", nrow(X), " rows match the recomputed profile.")
if (any(!X$profile_match)) say("CHECK: mismatched profiles mean the form logic differs from the codebook. Fix before the field.")

write.csv(X, file.path(SETTINGS$paths$clean, "respondents_consented.csv"), row.names = FALSE)
T <- to_long(X, cb, cats)
write.csv(T, file.path(SETTINGS$paths$clean, "trials_all.csv"), row.names = FALSE)
say("Trial-level file: ", nrow(T), " rows (", length(unique(T$id)), " learners x 24 emails).")
say("Next: Rscript 04_analysis/03_screening.R")
