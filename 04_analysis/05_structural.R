# 05_structural.R: the full reporting set for RQ1 and RQ2.
# (a) person-level scores and descriptives (arm x phase x metric, M, SD, N)
# (b) benchmark: the baseline's mixed ANOVA, with partial eta-squared
# (c) housekeeping: ANCOVA on post-test with pre-test as covariate (HC3 errors)
# (d) H1 transfer gap against the baseline's generic short-arm gain
# (e) MAIN: trial-level logistic mixed model with learner and email random effects (H2)
# Run: Rscript 04_analysis/05_structural.R
suppressPackageStartupMessages(library(lme4))
source("04_analysis/settings.R"); source("04_analysis/functions.R")
T <- read.csv(file.path(SETTINGS$paths$clean, "trials_itt.csv"), stringsAsFactors = FALSE)
metrics <- c("recall", "fa_rate", "accuracy", "f1", "accuracy_macro")

# ---- (a) person-level scores
P <- do.call(rbind, lapply(split(T, list(T$id, T$phase), drop = TRUE), function(d) {
  s <- score_block(d$said_phish == 1, d$phish == 1)
  macro <- mean(tapply(d$correct, d$band, mean))      # baseline-style accuracy (mean over difficulty bands)
  data.frame(id = d$id[1], arm = d$arm[1], role = d$role[1], device = d$device[1], phase = d$phase[1],
             t(s[c("recall", "fa_rate", "accuracy", "f1")]), accuracy_macro = macro)
}))
P$phase <- factor(P$phase, c("pre", "post")); P$arm <- factor(P$arm, c("generic", "adaptive"))
write.csv(P, file.path(SETTINGS$paths$clean, "person_scores.csv"), row.names = FALSE)
desc <- do.call(rbind, lapply(metrics, function(m) {
  a <- aggregate(P[[m]], list(arm = P$arm, phase = P$phase), function(x) c(M = mean(x), SD = sd(x), N = length(x)))
  data.frame(metric = m, arm = a$arm, phase = a$phase, M = round(a$x[, "M"], 3), SD = round(a$x[, "SD"], 3), N = a$x[, "N"])
}))
write_tab(desc, "table3_descriptives")

# ---- (b) benchmark mixed ANOVA (as in the baseline) and per-arm gains
anova_rows <- list(); gains <- list()
W <- reshape(P[, c("id", "arm", "role", "device", "phase", metrics)], idvar = c("id", "arm", "role", "device"),
             timevar = "phase", direction = "wide")
for (m in metrics) {
  f <- summary(aov(as.formula(paste(m, "~ arm * phase + Error(id/phase)")), data = P))
  between <- f[[1]][[1]]; within <- f[[2]][[1]]
  get <- function(tab, term) { r <- tab[trimws(rownames(tab)) == term, ]; res <- tab[trimws(rownames(tab)) == "Residuals", ]
    c(F = r$`F value`, df1 = r$Df, df2 = res$Df, p = r$`Pr(>F)`, np2 = r$`Sum Sq` / (r$`Sum Sq` + res$`Sum Sq`)) }
  for (term in list(list(between, "arm"), list(within, "phase"), list(within, "arm:phase")))
    anova_rows[[length(anova_rows) + 1]] <- data.frame(metric = m, effect = term[[2]], t(round(get(term[[1]], term[[2]]), 4)))
  for (a in levels(P$arm)) {
    g <- W[W$arm == a, paste0(m, ".post")] - W[W$arm == a, paste0(m, ".pre")]
    sd_av <- sqrt((var(W[W$arm == a, paste0(m, ".pre")]) + var(W[W$arm == a, paste0(m, ".post")])) / 2)
    n <- length(g); J <- 1 - 3 / (4 * (n - 1) - 1); ci <- t.test(g)$conf.int
    gains[[length(gains) + 1]] <- data.frame(metric = m, arm = a, n = n, gain = round(mean(g), 3),
      lo = round(ci[1], 3), hi = round(ci[2], 3), hedges_g = round(J * mean(g) / sd_av, 2))
  }
}
write_tab(do.call(rbind, anova_rows), "table_benchmark_mixed_anova")
G <- do.call(rbind, gains); write_tab(G, "table_gains_by_arm")

# ---- (c) ANCOVA, adaptive minus generic at post-test, adjusted for pre-test (HC3)
anc <- do.call(rbind, lapply(metrics, function(m) {
  d <- data.frame(pre = W[[paste0(m, ".pre")]], post = W[[paste0(m, ".post")]], arm = W$arm, role = W$role, device = W$device)
  fit <- lm(post ~ pre + arm + role + device, data = d)
  data.frame(metric = m, t(round(hc3_ci(fit, "armadaptive"), 4)))
}))
write_tab(anc, "table_ancova_adaptive_vs_generic")

# ---- (d) H1 transfer gap: KNUST generic gain minus baseline generic short-arm gain
tg <- do.call(rbind, lapply(c("accuracy", "recall", "f1"), function(m) {
  k <- G[G$metric == m & G$arm == "generic", ]
  se_k <- (k$hi - k$gain) / qt(0.975, k$n - 1)
  b <- SETTINGS$baseline$gain_generic_short[[m]]; se_b <- SETTINGS$baseline$se_gain_generic_short[[m]]
  gap <- k$gain - b; se <- sqrt(se_k^2 + se_b^2)
  data.frame(metric = m, knust_gain = k$gain, baseline_gain = b, gap = round(gap, 3),
             lo = round(gap - 1.96 * se, 3), hi = round(gap + 1.96 * se, 3),
             within_sesoi = abs(gap - 1.96 * se) <= SETTINGS$analysis$sesoi_points / 100 &
                            abs(gap + 1.96 * se) <= SETTINGS$analysis$sesoi_points / 100)
}))
write_tab(tg, "table2b_transfer_gap")

# ---- (e) MAIN: trial-level GLMM (H2)
T$form_order <- factor(T$form_order); T$role <- factor(T$role); T$device <- factor(T$device)
ctrl <- glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
f_slope <- correct ~ phish + post * adaptive + form_order + role + device + (1 + post | id) + (1 | email_id)
f_int   <- correct ~ phish + post * adaptive + form_order + role + device + (1 | id) + (1 | email_id)
m1 <- if (SETTINGS$analysis$glmm_random_slope) suppressMessages(glmer(f_slope, data = T, family = binomial, control = ctrl)) else NULL
if (is.null(m1) || isSingular(m1)) {
  say("Random slope fit was singular or switched off. Using random intercepts only (recorded in the table).")
  m1 <- glmer(f_int, data = T, family = binomial, control = ctrl); re_used <- "(1 | id) + (1 | email_id)"
} else re_used <- "(1 + post | id) + (1 | email_id)"
fe <- summary(m1)$coefficients; ci <- confint(m1, method = "Wald")[rownames(fe), ]
glmm_tab <- data.frame(term = rownames(fe), estimate = round(fe[, 1], 3), se = round(fe[, 2], 3),
                       odds_ratio = round(exp(fe[, 1]), 3), or_lo = round(exp(ci[, 1]), 3), or_hi = round(exp(ci[, 2]), 3),
                       p = signif(fe[, 4], 3), random_effects = re_used, row.names = NULL)
write_tab(glmm_tab, "table4_glmm_main")

# Points gained at post-test (adaptive minus generic), population-average over post-test trials
post_rows <- T[T$post == 1, ]
draws <- MASS::mvrnorm(2000, fixef(m1), as.matrix(vcov(m1)))
Xa <- model.matrix(~ phish + post * adaptive + form_order + role + device, transform(post_rows, adaptive = 1L))
Xg <- model.matrix(~ phish + post * adaptive + form_order + role + device, transform(post_rows, adaptive = 0L))
pts <- apply(draws, 1, function(b) 100 * (mean(plogis(Xa %*% b)) - mean(plogis(Xg %*% b))))
est <- 100 * (mean(plogis(Xa %*% fixef(m1))) - mean(plogis(Xg %*% fixef(m1))))
pts_tab <- data.frame(quantity = "Adaptive minus generic, correct judgements at post-test (points)",
                      estimate = round(est, 2), lo = round(quantile(pts, .025), 2), hi = round(quantile(pts, .975), 2),
                      sesoi_points = SETTINGS$analysis$sesoi_points,
                      decision = ifelse(quantile(pts, .025) > 0 & est >= SETTINGS$analysis$sesoi_points,
                                        "Meets the deploy rule", "Does not meet the deploy rule"))
write_tab(pts_tab, "table4b_points_at_post")

# False alarms must not rise (H2 condition): genuine emails only
g_fit <- glmer(correct ~ post * adaptive + form_order + (1 | id) + (1 | email_id),
               data = T[T$phish == 0, ], family = binomial, control = ctrl)
fa <- summary(g_fit)$coefficients["post:adaptive", ]
write_tab(data.frame(model = "Genuine emails only (correct rejection)", term = "post:adaptive",
                     estimate = round(fa[1], 3), se = round(fa[2], 3), p = signif(fa[4], 3),
                     reading = "A negative estimate means the adaptive arm raised false alarms"), "table4c_false_alarm_check")
saveRDS(list(m1 = m1, P = P, G = G, tg = tg), file.path(SETTINGS$paths$clean, "models_main.rds"))
say("Main model done (", re_used, "). Next: Rscript 04_analysis/06_options.R")
