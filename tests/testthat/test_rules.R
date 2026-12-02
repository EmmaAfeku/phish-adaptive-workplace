# Tests for the rules in 04_analysis/functions.R. Run: Rscript tests/run_tests.R
cats <- c("errors", "technical", "visual", "language", "tactics")
cb <- data.frame(email_id = sprintf("e%02d", 1:4), form = "A", phish = c(1, 1, 0, 0),
                 cue_errors = c(2, 0, 0, 1), cue_technical = c(3, 1, 0, 0), cue_visual = c(0, 0, 1, 0),
                 cue_language = c(1, 4, 0, 0), cue_tactics = c(0, 0, 0, 2), band = "easy")

test_that("consent rule keeps only rows with all five boxes ticked", {
  df <- data.frame(consent1 = c("yes", "yes"), consent2 = "yes", consent3 = c("yes", "no"), consent4 = "yes", consent5 = "yes")
  out <- apply_consent_rule(df, paste0("consent", 1:5))
  expect_equal(nrow(out), 1)
  expect_equal(attr(out, "dropped_no_consent"), 1)
})
test_that("consent rule refuses a partial set of consent columns", {
  df <- data.frame(consent1 = "yes", consent2 = "yes")
  expect_error(apply_consent_rule(df, paste0("consent", 1:5)), "Consent columns incomplete")
})
test_that("scoring gives recall, false alarms, accuracy and F1 from one confusion matrix", {
  s <- score_block(said_phish = c(TRUE, FALSE, TRUE, FALSE), phish = c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(unname(s["recall"]), 0.5); expect_equal(unname(s["fa_rate"]), 0.5)
  expect_equal(unname(s["accuracy"]), 0.5); expect_equal(unname(s["f1"]), 0.5)
})
test_that("profile key takes the top two missed categories in fixed order, plus the false-alarm flag", {
  expect_equal(profile_key(c("e01", "e02"), FALSE, cb, cats, 2), "technical+language|noFA")
  expect_equal(profile_key("e01", TRUE, cb, cats, 2), "errors+technical|FA")
  expect_equal(profile_key(character(0), FALSE, cb, cats, 2), "none|noFA")
})
test_that("there are 32 unique profile keys", {
  k <- all_profile_keys(cats); expect_length(k, 32); expect_equal(length(unique(k)), 32)
})
test_that("matched flag marks phishing emails that carry a missed category, never genuine ones", {
  expect_equal(matched_flag(cb[1, ], "technical+language|noFA", cats), 1L)
  expect_equal(matched_flag(cb[1, ], "visual|noFA", cats), 0L)
  expect_equal(matched_flag(cb[3, ], "visual|FA", cats), 0L)
})
test_that("recomputed profile matches what the form should serve", {
  r <- data.frame(form_order = "A_first", resp_e01 = "legitimate", resp_e02 = "phishing",
                  resp_e03 = "phishing", resp_e04 = "legitimate")
  expect_equal(recompute_profile(r, cb, cats, 2), "errors+technical|FA")
})
test_that("Kobo exports are read with either separator and without group prefixes", {
  f1 <- tempfile(fileext = ".csv"); f2 <- tempfile(fileext = ".csv")
  writeLines(c("_uuid;pre/pre_e01;react/q1", "a1;phishing;4"), f1)
  writeLines(c("_uuid,pre_e01,q1", "a1,phishing,4"), f2)
  for (f in c(f1, f2)) {
    X <- read_export(f)
    expect_equal(names(X), c("_uuid", "pre_e01", "q1")); expect_equal(X$q1, 4L)
  }
})
