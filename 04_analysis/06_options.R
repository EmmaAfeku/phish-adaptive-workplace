# 06_options.R: analysis options.
# Pairing A (default): H3 matched-cue test, plus a per-protocol robustness refit of the main model.
# Pairing B (ANALYSIS_OPTION=sdt): signal-detection probit mixed model (sensitivity d' and bias c), and
# with BAYES=1 a Bayesian logistic mixed model (brms) with baseline-informed priors and a +/-3-point ROPE.
# Run: Rscript 04_analysis/06_options.R          (Pairing B: ANALYSIS_OPTION=sdt Rscript 04_analysis/06_options.R)
suppressPackageStartupMessages(library(lme4))
source("04_analysis/settings.R"); source("04_analysis/functions.R")
T <- read.csv(file.path(SETTINGS$paths$clean, "trials_itt.csv"), stringsAsFactors = FALSE)
ctrl <- glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
tab <- function(m, keep) { fe <- summary(m)$coefficients[keep, , drop = FALSE]
  data.frame(term = rownames(fe), estimate = round(fe[, 1], 3), se = round(fe[, 2], 3),
             odds_ratio = round(exp(fe[, 1]), 3), p = signif(fe[, 4], 3), row.names = NULL) }

# ---- H3: matched-cue test. matched = 1 for post-test phishing emails carrying a missed category.
m3 <- glmer(correct ~ phish + post * adaptive * matched + form_order + role + device + (1 | id) + (1 | email_id),
            data = T, family = binomial, control = ctrl)
write_tab(tab(m3, c("post:adaptive", "post:adaptive:matched")), "table4d_matched_cue_H3")

# ---- Robustness: per-protocol set (speed, training dwell and straight-lining flags removed)
mpp <- glmer(correct ~ phish + post * adaptive + form_order + role + device + (1 | id) + (1 | email_id),
             data = T[T$set_pp, ], family = binomial, control = ctrl)
write_tab(tab(mpp, "post:adaptive"), "table_robust_per_protocol")
saveRDS(list(m3 = m3), file.path(SETTINGS$paths$clean, "models_options.rds"))

if (SETTINGS$analysis$option == "sdt") {
  T$phish_c <- T$phish - 0.5        # with +/-0.5 coding the phish_c coefficient is d'; minus the intercept is c
  ms <- glmer(said_phish ~ phish_c * post * adaptive + form_order + (1 | id) + (1 | email_id),
              data = T, family = binomial(link = "probit"), control = ctrl)
  out <- tab(ms, c("phish_c", "phish_c:post", "phish_c:post:adaptive", "post:adaptive"))
  out$reading <- c("Sensitivity d' at pre-test (generic)", "Change in d' after generic training",
                   "Extra change in d' from adaptive training", "Change in bias toward saying phishing (adaptive)")
  out$odds_ratio <- NULL
  write_tab(out, "table_sdt_probit")
  if (Sys.getenv("BAYES") == "1") {
    if (!requireNamespace("brms", quietly = TRUE)) stop("Install brms for the Bayesian option (Appendix A, A11).", call. = FALSE)
    pri <- c(brms::prior(normal(0.54, 0.25), class = "b", coef = "post"),       # baseline generic gain on the logit scale
             brms::prior(normal(0, 0.5), class = "b", coef = "post:adaptive"),  # sceptical prior for adaptation
             brms::prior(normal(0, 1), class = "b"))
    mb <- brms::brm(correct ~ phish + post * adaptive + form_order + (1 | id) + (1 | email_id), data = T,
                    family = brms::bernoulli(), prior = pri, chains = 2, iter = 1500, seed = SETTINGS$seed, refresh = 0)
    dr <- as.matrix(mb, variable = c("b_Intercept", "b_phish", "b_post", "b_adaptive", "b_post:adaptive", "b_form_orderB_first"))
    pr <- T[T$post == 1, ]
    pts <- apply(dr, 1, function(b) 100 * mean(plogis(b[1] + b[2] * pr$phish + b[3] + b[4] + b[5] + b[6] * (pr$form_order == "B_first")) -
                                               plogis(b[1] + b[2] * pr$phish + b[3] + b[6] * (pr$form_order == "B_first"))))
    write_tab(data.frame(estimate_points = round(median(pts), 2), lo = round(quantile(pts, .025), 2), hi = round(quantile(pts, .975), 2),
                         p_above_sesoi = round(mean(pts >= SETTINGS$analysis$sesoi_points), 3),
                         p_in_rope_3pts = round(mean(abs(pts) < 3), 3)), "table_bayes_points")
  }
}
say("Options done (Pairing ", if (SETTINGS$analysis$option == "sdt") "B" else "A", "). Next: Rscript 04_analysis/07_figures.R")
