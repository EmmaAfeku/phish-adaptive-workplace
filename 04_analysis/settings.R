# settings.R: every analysis choice lives here. No script hard-codes a setting.
# Change a value here, commit, and note the change in 06_docs/settings_log.md.

SETTINGS <- list(
  seed = 20261111,

  # "rehearsal" runs on simulated data (demo). "real" runs on your KoboToolbox export.
  mode = Sys.getenv("RUN_MODE", unset = "rehearsal"),

  paths = list(
    raw_export       = "03_data/raw/kobo_export.csv",            # real data: never pushed to GitHub
    rehearsal_export = "03_data/rehearsal/REHEARSAL_kobo_export.csv",
    codebook_real    = "02_instrument/email_codebook.csv",       # you build this (24 emails)
    codebook_rehears = "03_data/rehearsal/REHEARSAL_email_codebook.csv",
    experts_real     = "02_instrument/expert_ratings.csv",
    experts_rehears  = "03_data/rehearsal/REHEARSAL_expert_ratings.csv",
    clean            = "03_data/clean",
    tables           = "05_results/tables",
    figures          = "05_results/figures",
    baseline_dir     = Sys.getenv("BASELINE_DIR", unset = "03_data/baseline")  # figshare package, unzipped
  ),

  # Baseline open data: Greco et al. (2025), figshare 10.6084/m9.figshare.30664793 (version 2, CC BY 4.0)
  baseline = list(
    figshare_api = "https://api.figshare.com/v2/articles/30664793/versions/2",
    files = c(study1 = "analysis_inputs/study1_data.csv",
              study2 = "analysis_inputs/study2_data.csv",
              difficulty = "outputs/outputs_study2_difficulty_personalization_clean_400/difficulty_analysis_dataset.csv"),
    md5 = c(study1 = "2e7390af5397f40ce2b38832570a94e7",
            study2 = "594890af2fce201565c637d1ece2d13e",
            difficulty = "fbbee6279c4491bc0b030a8551955257"),
    # Generic short-arm gain in the open data (post minus pre). Used for the transfer gap (H1).
    gain_generic_short = c(accuracy = 0.102, recall = 0.133, f1 = 0.100),
    se_gain_generic_short = c(accuracy = 0.0177, recall = 0.0231, f1 = 0.0200)   # DERIVED: SD/sqrt(100)
  ),

  design = list(
    n_emails = 24, per_form = 12, per_type_per_form = 6,
    cue_categories = c("errors", "technical", "visual", "language", "tactics"),  # NIST Phish Scale cue types
    top_k_missed = 2
  ),

  screening = list(
    consent_cols   = paste0("consent", 1:5),
    attention_cols = c("att1", "att2"),
    attention_keys = c(att1 = "legitimate", att2 = "phishing"),  # set to match your two instructed emails
    pilot_median_minutes = 20,   # ASSUMPTION: replace with the field-pilot median
    speed_fraction = 1 / 3,      # flag totals below this share of the pilot median
    min_training_seconds = 90    # flag training dwell below this
  ),

  # Rehearsal (demo) parameters. Calibrated to the baseline's generic arm (pre about .70, post about .80).
  rehearsal = list(
    n_recruited = 260, p_staff = 0.38, p_phone = 0.6,
    p_pre = 0.70, p_post = 0.80,
    adapt_effect_logit = 0.30, matched_extra_logit = 0.35,  # ASSUMPTION: demo only
    sd_learner = 0.8, sd_email = 0.8, sd_gain = 0.3,
    n_bad = c(partial_consent = 8, attention_fail = 6, speed = 5, straight = 4, duplicate = 3)
  ),

  analysis = list(
    sesoi_points = 6, alpha = 0.05, boot_reps = 300,
    glmm_random_slope = TRUE,     # tries (1 + post | id); falls back to (1 | id) if the fit is singular
    option = Sys.getenv("ANALYSIS_OPTION", unset = "A")   # "A" (Pairing A) or "sdt" (Pairing B)
  ),

  cost = list(
    # CHECK: fill from your provider's price page and your generation log before the real run.
    generation_usd_generic = NA_real_,    # total API cost of the 10 generic module sets (from 03_library/generation_log.csv)
    generation_usd_adaptive = NA_real_,   # total API cost of the 96 adaptive module sets
    learners_per_year = NA_integer_,      # CHECK with UITS: learners a year who would take the training
    learner_hour_value_usd = NA_real_     # CHECK with UITS: value of one hour of learner time
  ),

  watermark = "SYNTHETIC DEMO DATA - not a result"
)

if (SETTINGS$mode == "rehearsal") {
  SETTINGS$paths$export   <- SETTINGS$paths$rehearsal_export
  SETTINGS$paths$codebook <- SETTINGS$paths$codebook_rehears
  SETTINGS$paths$experts  <- SETTINGS$paths$experts_rehears
} else {
  SETTINGS$paths$export   <- SETTINGS$paths$raw_export
  SETTINGS$paths$codebook <- SETTINGS$paths$codebook_real
  SETTINGS$paths$experts  <- SETTINGS$paths$experts_real
}
for (d in c(SETTINGS$paths$clean, SETTINGS$paths$tables, SETTINGS$paths$figures, "03_data/rehearsal"))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
set.seed(SETTINGS$seed)
