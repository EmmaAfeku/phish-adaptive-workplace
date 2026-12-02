# 07_figures.R: figures for the paper. Greyscale with one olive highlight (the adaptive arm).
# Fig 2 transfer gap (RQ2, H1). Fig 3 pre/post by arm and email type (RQ1, H2). Fig 4 matched-cue effect (H3).
# Run: Rscript 04_analysis/07_figures.R      Outputs: 05_results/figures/*.png
source("04_analysis/settings.R"); source("04_analysis/functions.R")
mods <- readRDS(file.path(SETTINGS$paths$clean, "models_main.rds")); G <- mods$G; P <- mods$P
T <- read.csv(file.path(SETTINGS$paths$clean, "trials_itt.csv"), stringsAsFactors = FALSE)
cols <- c(baseline = "grey70", generic = "grey35", adaptive = OLIVE)

# ---- Figure 2: training gains, baseline generic short arm vs KNUST arms
png(fig_path("fig2_transfer_gap"), width = 1700, height = 1050, res = 200)
par(mar = c(4, 5, 3, 1))
ms <- c("accuracy", "recall", "f1"); x <- seq_along(ms)
plot(NA, xlim = c(0.5, 3.5), ylim = c(-0.05, 0.35), xaxt = "n", xlab = "", ylab = "Gain, post-test minus pre-test",
     main = "Figure 2. Training gains: baseline generic arm and KNUST arms", cex.main = 0.95)
axis(1, at = x, labels = c("Accuracy", "Recall", "F1")); abline(h = 0, col = "grey80")
b <- SETTINGS$baseline$gain_generic_short[ms]; bse <- SETTINGS$baseline$se_gain_generic_short[ms]
segments(x - 0.2, b - 1.96 * bse, x - 0.2, b + 1.96 * bse, col = cols["baseline"], lwd = 2)
points(x - 0.2, b, pch = 15, col = cols["baseline"], cex = 1.3)
for (k in seq_along(c("generic", "adaptive"))) {
  a <- c("generic", "adaptive")[k]; g <- G[G$arm == a & G$metric %in% ms, ]; g <- g[match(ms, g$metric), ]
  segments(x + (k - 1) * 0.2, g$lo, x + (k - 1) * 0.2, g$hi, col = cols[a], lwd = 2)
  points(x + (k - 1) * 0.2, g$gain, pch = c(16, 17)[k], col = cols[a], cex = 1.3)
}
legend("topleft", c("Baseline generic short arm (Greco et al., 2025, open data)", "KNUST generic", "KNUST adaptive"),
       col = cols, pch = c(15, 16, 17), bty = "n", cex = 0.75)
watermark(); invisible(dev.off())

# ---- Figure 3: pre and post by arm and email type
png(fig_path("fig3_arm_by_phase"), width = 1700, height = 1050, res = 200)
par(mfrow = c(1, 2), mar = c(4, 4.5, 3, 1), oma = c(0, 0, 1.6, 0))
for (spec in list(list("recall", "Phishing emails caught (recall)"), list("fa_rate", "Genuine emails flagged (false alarms)"))) {
  m <- spec[[1]]
  a <- aggregate(P[[m]], list(arm = P$arm, phase = P$phase), function(v) c(mean(v), qt(.975, length(v) - 1) * sd(v) / sqrt(length(v))))
  plot(NA, xlim = c(0.7, 2.3), ylim = c(0, 1), xaxt = "n", xlab = "", ylab = spec[[2]], main = spec[[2]], cex.main = 0.85)
  axis(1, at = 1:2, labels = c("Pre-test", "Post-test"))
  for (arm in c("generic", "adaptive")) {
    s <- a[a$arm == arm, ]; s <- s[order(s$phase), ]; off <- if (arm == "generic") -0.04 else 0.04
    lines(1:2 + off, s$x[, 1], col = cols[arm], lwd = 2)
    arrows(1:2 + off, s$x[, 1] - s$x[, 2], 1:2 + off, s$x[, 1] + s$x[, 2], angle = 90, code = 3, length = 0.03, col = cols[arm])
    points(1:2 + off, s$x[, 1], pch = if (arm == "generic") 16 else 17, col = cols[arm])
  }
  if (m == "recall") legend("bottomright", c("Generic", "Adaptive"), col = cols[2:3], pch = 16:17, lwd = 2, bty = "n", cex = 0.8)
}
mtext("Figure 3. Pre-test and post-test by arm and email type", outer = TRUE, font = 2, cex = 0.95)
watermark(); invisible(dev.off())

# ---- Figure 4: post-test phishing detection on emails that match or do not match the learner's missed cues
ph <- T[T$post == 1 & T$phish == 1, ]
a4 <- aggregate(correct ~ id + arm + matched, data = ph, FUN = mean)
s4 <- aggregate(correct ~ arm + matched, data = a4, FUN = function(v) c(mean(v), qt(.975, length(v) - 1) * sd(v) / sqrt(length(v))))
png(fig_path("fig4_matched_cue"), width = 1700, height = 1050, res = 200)
par(mar = c(4, 5, 3, 1))
plot(NA, xlim = c(0.6, 2.4), ylim = c(0.4, 1), xaxt = "n", xlab = "", ylab = "Post-test phishing emails caught",
     main = "Figure 4. Matched-cue test (H3)", cex.main = 0.95)
axis(1, at = 1:2, labels = c("Email does not carry a missed cue", "Email carries a missed cue"))
for (arm in c("generic", "adaptive")) {
  s <- s4[s4$arm == arm, ]; s <- s[order(s$matched), ]; off <- if (arm == "generic") -0.05 else 0.05
  lines(1:2 + off, s$correct[, 1], col = cols[arm], lwd = 2)
  arrows(1:2 + off, s$correct[, 1] - s$correct[, 2], 1:2 + off, s$correct[, 1] + s$correct[, 2], angle = 90, code = 3, length = 0.03, col = cols[arm])
  points(1:2 + off, s$correct[, 1], pch = if (arm == "generic") 16 else 17, col = cols[arm])
}
legend("bottomleft", c("Generic", "Adaptive"), col = cols[2:3], pch = 16:17, lwd = 2, bty = "n", cex = 0.8)
watermark(); invisible(dev.off())
say("Figures written to ", SETTINGS$paths$figures, ". Next: Rscript 04_analysis/08_rebuild_baseline.R")
