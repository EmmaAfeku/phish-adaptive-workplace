# 08_rebuild_baseline.R: rebuilds Greco et al. (2025) from its open data (figshare, CC BY 4.0) and
# writes the replication record (Supporting objective A, Table 2).
# The data are fetched at run time and never committed (third-party files stay at their source).
# Run: Rscript 04_analysis/08_rebuild_baseline.R
#   Offline or behind a firewall: download the figshare package by hand, unzip it, then
#   BASELINE_DIR=/path/to/unzipped Rscript 04_analysis/08_rebuild_baseline.R
suppressPackageStartupMessages(library(lme4))
source("04_analysis/settings.R"); source("04_analysis/functions.R")
B <- SETTINGS$baseline; dir <- SETTINGS$paths$baseline_dir
f <- file.path(dir, B$files); names(f) <- names(B$files)
if (!all(file.exists(f))) {
  say("Baseline files not found in ", dir, ". Trying the figshare download ...")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE); zf <- file.path(dir, "figshare_v2.zip")
  ok <- tryCatch({ download.file("https://ndownloader.figshare.com/articles/30664793/versions/2", zf, mode = "wb", quiet = TRUE); TRUE },
                 error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) { unzip(zf, exdir = dir); inner <- list.files(dir, pattern = "\\.zip$", full.names = TRUE) }
  if (!ok || !all(file.exists(f))) {
    say("Download failed. Get the package from https://doi.org/10.6084/m9.figshare.30664793 (version 2), unzip it, ",
        "and set BASELINE_DIR (Appendix A, section A7). Skipping the rebuild for now.")
    HAVE_BASELINE <- FALSE
  }
}
if (!exists("HAVE_BASELINE")) HAVE_BASELINE <- TRUE
if (HAVE_BASELINE) {
md5 <- vapply(f, function(x) digest::digest(file = x, algo = "md5"), "")
if (any(md5 != B$md5)) stop("Checksum mismatch for: ", paste(names(B$files)[md5 != B$md5], collapse = ", "),
                            ". You may hold a different version. Use version 2 of the figshare record.", call. = FALSE)
say("Baseline files found and checksums match (figshare version 2).")
s1 <- read.csv(f[["study1"]], sep = ";"); s2 <- read.csv(f[["study2"]], sep = ";")
for (d in c("s1", "s2")) { x <- get(d); x$phase <- factor(x$phase, c("Pre", "Post")); assign(d, x) }

aovp <- function(df, dv, between) {
  s <- summary(aov(as.formula(paste(dv, "~", between, "* phase + Error(participant_id/phase)")), data = df))
  w <- s[[2]][[1]]; rn <- trimws(rownames(w)); res <- w[rn == "Residuals", ]
  g <- function(term) { r <- w[rn == term, ]; c(F = r$`F value`, p = r$`Pr(>F)`, np2 = r$`Sum Sq` / (r$`Sum Sq` + res$`Sum Sq`), df2 = res$Df) }
  list(phase = g("phase"), inter = g(paste0(between, ":phase")))
}
rows <- list()
add <- function(q, rep, reb, anchor, tol) rows[[length(rows) + 1]] <<- data.frame(quantity = q, reported = rep,
  note = if (grepl("^S2", q) && !is.na(rep)) "deposit N = 400, paper tests imply N = 398" else "",
  rebuilt = round(reb, 3), anchor = anchor,
  status = ifelse(is.na(rep), "NEW (not in paper)", ifelse(abs(reb - rep) <= tol, "MATCH",
                  ifelse(abs(reb - rep) <= 3 * tol, "WITHIN ROUNDING", "DIFFERS"))))

# Study 1 (N = 80)
for (m in c("accuracy", "recall", "f1")) {
  a <- aovp(s1, m, "prompting")
  add(paste("S1 phase F,", m), c(accuracy = 11.62, recall = 15.83, f1 = 10.04)[[m]], a$phase[["F"]], "Tab 4", 0.01)
  add(paste("S1 phase partial eta-sq,", m), c(accuracy = .133, recall = .172, f1 = .117)[[m]], a$phase[["np2"]], "Tab 4", 0.001)
  add(paste("S1 prompting x phase p,", m), c(accuracy = .935, recall = .435, f1 = .843)[[m]], a$inter[["p"]], "Tab 4", 0.001)
}
dp <- s1[s1$prompting == "direct-profile-long" & s1$phase == "Post", ]
add("S1 direct-profile post accuracy", .822, mean(dp$accuracy), "Tab 3", 0.0005)

# Study 2 (N = 400 in the deposit; the paper's tests imply 398)
for (m in c("accuracy", "recall", "f1")) {
  a <- aovp(s2, m, "prompting")
  add(paste("S2 phase F (4 arms),", m), c(accuracy = 87.81, recall = 103.89, f1 = 75.43)[[m]], a$phase[["F"]], "p. 15 (df 394)", 0.5)
  add(paste("S2 phase partial eta-sq,", m), c(accuracy = .182, recall = .209, f1 = .161)[[m]], a$phase[["np2"]], "p. 15", 0.002)
}
s2$length <- sub(".*-", "", s2$prompting); s2$pers <- sub("-.*", "", s2$prompting)
al <- aovp(s2, "accuracy", "length")
lm_between <- summary(aov(accuracy ~ length * phase + Error(participant_id/phase), data = s2))[[1]][[1]]
add("S2 length main effect F, accuracy", 3.92, lm_between[trimws(rownames(lm_between)) == "length", "F value"], "Tab 10 (df 396)", 0.05)
add("S2 length main effect p, accuracy", .048, lm_between[trimws(rownames(lm_between)) == "length", "Pr(>F)"], "Tab 10", 0.001)
add("S2 length x phase p, accuracy", NA, al$inter[["p"]], "not reported", 0)
ap <- aovp(s2, "accuracy", "pers")
add("S2 personalisation x phase p, accuracy", NA, ap$inter[["p"]], "not reported (factorial not retained, p. 17)", 0)
gs <- s2[s2$prompting == "generic-short", ]
add("S2 generic-short pre accuracy", .696, mean(gs$accuracy[gs$phase == "Pre"]), "Tab 6", 0.0005)
add("S2 generic-short post accuracy", .798, mean(gs$accuracy[gs$phase == "Post"]), "Tab 6", 0.0005)
W <- reshape(s2[, c("participant_id", "pers", "length", "phase", "accuracy", "recall", "f1")],
             idvar = c("participant_id", "pers", "length"), timevar = "phase", direction = "wide")
for (m in c("accuracy", "recall", "f1")) {
  d <- data.frame(pre = W[[paste0(m, ".Pre")]], post = W[[paste0(m, ".Post")]], pers = W$pers, length = W$length)
  fit <- lm(post ~ pre + pers + length, data = d)
  add(paste("S2 ANCOVA personalised minus generic,", m), NA, hc3_ci(fit, "perspersonalized")[["estimate"]], "new: HC3 ANCOVA", 0)
  add(paste("S2 ANCOVA short minus long,", m), NA, hc3_ci(fit, "lengthshort")[["estimate"]], "new: HC3 ANCOVA", 0)
}
# Partial item-level model: binomial GLMM on phishing-only difficulty cells (2 emails per cell)
D <- read.csv(f[["difficulty"]])
L <- rbind(transform(D, post = 0L, acc = Pre), transform(D, post = 1L, acc = Post))
L$k <- round(2 * L$acc); L$pers <- as.integer(L$personalization == "Personalized")
g <- glmer(cbind(k, 2 - k) ~ post * pers + difficulty + (1 | participant_id), data = L, family = binomial,
           control = glmerControl(optimizer = "bobyqa", calc.derivs = FALSE))
add("S2 binomial GLMM post x personalised (log-odds), phishing cells", NA, fixef(g)[["post:pers"]], "new: difficulty cells", 0)

R <- do.call(rbind, rows)
# Real (open) baseline data, so no REHEARSAL prefix in either mode
write.csv(R, file.path(SETTINGS$paths$tables, "table2_replication_record.csv"), row.names = FALSE)
md <- c("# Replication log: Greco et al. (2025), figshare version 2", "",
        paste0("Run on ", format(Sys.Date()), " with ", R.version.string, ", lme4 ", packageVersion("lme4"), ". Checksums matched."), "",
        "| Quantity | Reported | Rebuilt | Anchor | Status | Note |", "|---|---|---|---|---|---|",
        sprintf("| %s | %s | %s | %s | %s | %s |", R$quantity, ifelse(is.na(R$reported), "-", R$reported), R$rebuilt, R$anchor, R$status, R$note),
        "", "Notes: the deposit holds 400 Study 2 participants. The paper's Study 2 tests imply 398, so small F differences are expected.",
        "Write every DIFFERS or NEW row up in neutral words, with credit to the authors' open deposit.")
dir.create("01_audit", showWarnings = FALSE); writeLines(md, "01_audit/replication_log.md")
print(R[, c("quantity", "reported", "rebuilt", "status")], row.names = FALSE)
say("Replication log written to 01_audit/replication_log.md. Next: Rscript 04_analysis/09_cost_table.R")
}
