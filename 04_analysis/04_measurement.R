# 04_measurement.R: quality of the instrument before any effect is read.
# KR-20 per form and phase, form equivalence, ceiling share, expert content validity (I-CVI, S-CVI/Ave)
# and two-rater agreement on Phish Scale cue counts (ICC, two-way, absolute agreement, single rater).
# Run: Rscript 04_analysis/04_measurement.R
source("04_analysis/settings.R"); source("04_analysis/functions.R")
T <- read.csv(file.path(SETTINGS$paths$clean, "trials_itt.csv"), stringsAsFactors = FALSE)

kr20 <- function(M) { k <- ncol(M); p <- colMeans(M); v <- var(rowSums(M)); (k / (k - 1)) * (1 - sum(p * (1 - p)) / v) }
rel <- do.call(rbind, lapply(split(T, list(T$form, T$phase)), function(d) {
  M <- tapply(d$correct, list(d$id, d$email_id), mean)
  data.frame(form = d$form[1], phase = d$phase[1], learners = nrow(M), items = ncol(M), kr20 = round(kr20(M), 3))
}))
write_tab(rel, "table_kr20")

pre <- aggregate(correct ~ id + form, data = T[T$phase == "pre", ], FUN = mean)
tt <- t.test(correct ~ form, data = pre)
eq <- data.frame(contrast = "Pre-test accuracy, form A minus form B", diff = round(unname(diff(rev(tt$estimate))), 3),
                 lo = round(tt$conf.int[1], 3), hi = round(tt$conf.int[2], 3), p = round(tt$p.value, 3),
                 rule = "Forms treated as equivalent if the 95% CI lies within +/-0.05 (ASSUMPTION)")
write_tab(eq, "table_form_equivalence")

ph <- T[T$phish == 1, ]
rec <- aggregate(correct ~ id + phase, data = ph, FUN = mean)
ceil <- aggregate(correct ~ phase, data = rec, FUN = function(x) round(mean(x == 1), 3))
names(ceil)[2] <- "share_full_recall"
write_tab(ceil, "table_ceiling")

E <- read.csv(SETTINGS$paths$experts, stringsAsFactors = FALSE)
icvi <- aggregate(realism ~ draft_id, data = E, FUN = function(x) mean(x >= 3))
names(icvi)[2] <- "i_cvi"
icvi$experts <- as.vector(table(E$draft_id)[icvi$draft_id])
icvi$keep <- icvi$i_cvi >= 0.78
# Label agreement: does the expert's own label match the label the draft was written to carry?
key_file <- "02_instrument/draft_key.csv"
if ("label_given" %in% names(E) && file.exists(key_file)) {
  K <- read.csv(key_file, stringsAsFactors = FALSE)
  E$label_agree <- ifelse(E$label_given == K$intended_label[match(E$draft_id, K$draft_id)], "yes", "no")
}
if ("label_agree" %in% names(E)) {
  la <- aggregate(label_agree ~ draft_id, data = E, FUN = function(x) mean(x == "yes"))
  icvi$label_agreement <- round(la$label_agree[match(icvi$draft_id, la$draft_id)], 3)
}
write_tab(icvi, "table_icvi")
say("S-CVI/Ave = ", round(mean(icvi$i_cvi), 3), " over ", nrow(icvi), " drafts. Drafts meeting I-CVI .78: ", sum(icvi$keep))

icc_a1 <- function(Y) {   # Y: subjects x raters
  n <- nrow(Y); k <- ncol(Y); gm <- mean(Y)
  msr <- k * sum((rowMeans(Y) - gm)^2) / (n - 1); msc <- n * sum((colMeans(Y) - gm)^2) / (k - 1)
  mse <- sum((Y - outer(rowMeans(Y), rep(1, k)) - outer(rep(1, n), colMeans(Y)) + gm)^2) / ((n - 1) * (k - 1))
  (msr - mse) / (msr + (k - 1) * mse + k * (msc - mse) / n)
}
cc_file <- if (SETTINGS$mode == "rehearsal") "03_data/rehearsal/REHEARSAL_cue_counts.csv" else "02_instrument/cue_counts.csv"
if (file.exists(cc_file)) {
  CC <- read.csv(cc_file, stringsAsFactors = FALSE)
  W <- reshape(CC, idvar = c("email_id", "category"), timevar = "rater", direction = "wide")
  icc <- rbind(data.frame(category = "all", icc_a1 = round(icc_a1(as.matrix(W[, grep("^count", names(W))])), 3)),
               do.call(rbind, lapply(split(W, W$category), function(d)
                 data.frame(category = d$category[1], icc_a1 = round(icc_a1(as.matrix(d[, grep("^count", names(d))])), 3)))))
  write_tab(icc, "table_cue_count_icc")
} else say("No cue-count file yet (", cc_file, "). Skipped the ICC.")
say("Next: Rscript 04_analysis/05_structural.R")
