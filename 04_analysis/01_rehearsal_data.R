# 01_rehearsal_data.R: builds REHEARSAL data so the whole pipeline runs before any real response exists.
# Run: Rscript 04_analysis/01_rehearsal_data.R
# Outputs (all labelled REHEARSAL, never reported): email codebook, KoboToolbox-style export,
# expert ratings and two-rater cue counts. Calibrated to the baseline's generic arm [Greco et al., 2025, Tab 6].
source("04_analysis/settings.R"); source("04_analysis/functions.R")
S <- SETTINGS$rehearsal; cats <- SETTINGS$design$cue_categories

# ---- 1. Email codebook: 24 emails, forms A and B, 6 phishing + 6 genuine each, 2 per difficulty band
topics <- c("mobile_money", "student_portal", "scholarship", "src_notice", "ecg_prepaid", "it_account")
cb <- expand.grid(type = c(1, 0), topic = topics, form = c("A", "B"), stringsAsFactors = FALSE)
cb <- cb[order(cb$form, -cb$type, cb$topic), ]
cb$email_id <- sprintf("e%02d", seq_len(nrow(cb)))
cb$phish <- cb$type
cb$band <- rep(rep(c("easy", "easy", "medium", "medium", "hard", "hard"), 2), 2)
cb$lure_source <- ifelse(cb$phish == 1, rep(c("llm", "human"), length.out = nrow(cb)), "genuine")
total_cues <- ifelse(cb$phish == 1,
                     c(easy = 16, medium = 11, hard = 5)[cb$band],
                     c(easy = 3, medium = 8, hard = 14)[cb$band])     # genuine: many cues = hard
for (ct in cats) cb[[paste0("cue_", ct)]] <- 0L
for (i in seq_len(nrow(cb))) {
  probs <- prop.table(runif(length(cats), 0.2, 1))
  cb[i, paste0("cue_", cats)] <- as.vector(rmultinom(1, total_cues[i], probs))
}
cb$difficulty_logit <- c(easy = 0.8, medium = 0, hard = -0.8)[cb$band] + rnorm(nrow(cb), 0, 0.4)
cb <- cb[, c("email_id", "form", "phish", "topic", "band", "lure_source", paste0("cue_", cats), "difficulty_logit")]
write.csv(cb, SETTINGS$paths$codebook_rehears, row.names = FALSE)

# ---- 2. Learners, random assignment in blocks of 4 by role x device
n <- S$n_recruited
L <- data.frame(id = sprintf("R%04d", 1:n),
                role = ifelse(runif(n) < S$p_staff, "staff", "student"),
                device = ifelse(runif(n) < S$p_phone, "phone", "laptop"),
                form_order = sample(c("A_first", "B_first"), n, replace = TRUE),
                u0 = rnorm(n, 0, S$sd_learner), u1 = rnorm(n, 0, S$sd_gain), stringsAsFactors = FALSE)
L$arm <- NA_character_
for (g in split(seq_len(n), paste(L$role, L$device))) {
  blocks <- ceiling(length(g) / 4)
  L$arm[g] <- unlist(replicate(blocks, sample(rep(c("generic", "adaptive"), 2)), simplify = FALSE))[seq_along(g)]
}

# ---- 3. Responses: pre-test, profile, then post-test with the (demo) adaptive effect
b0 <- qlogis(S$p_pre); bpost <- qlogis(S$p_post) - qlogis(S$p_pre)
answer <- function(correct, phish) ifelse(correct == 1, ifelse(phish == 1, "phishing", "legitimate"),
                                          ifelse(phish == 1, "legitimate", "phishing"))
resp <- matrix(NA_character_, n, nrow(cb), dimnames = list(NULL, paste0("resp_", cb$email_id)))
L$profile_key <- NA_character_
for (i in seq_len(n)) {
  pre_form <- if (L$form_order[i] == "A_first") "A" else "B"
  pre <- cb$form == pre_form
  pc <- rbinom(sum(pre), 1, plogis(b0 + L$u0[i] + cb$difficulty_logit[pre]))
  resp[i, pre] <- answer(pc, cb$phish[pre])
  said <- resp[i, pre] == "phishing"
  key <- profile_key(cb$email_id[pre][cb$phish[pre] == 1 & !said], any(cb$phish[pre] == 0 & said), cb, cats,
                     SETTINGS$design$top_k_missed)
  L$profile_key[i] <- key
  post <- !pre; ad <- as.integer(L$arm[i] == "adaptive")
  m <- vapply(which(post), function(j) matched_flag(cb[j, ], key, cats), 1L)
  eta <- b0 + L$u0[i] + cb$difficulty_logit[post] + bpost + L$u1[i] + ad * S$adapt_effect_logit + ad * m * S$matched_extra_logit
  resp[i, post] <- answer(rbinom(sum(post), 1, plogis(eta)), cb$phish[post])
}
L$module_id <- ifelse(L$arm == "adaptive", paste0("adaptive|", L$profile_key, "|v", sample(1:3, n, TRUE)),
                      paste0("generic|v", sprintf("%02d", sample(1:10, n, TRUE))))

# ---- 4. Export columns as KoboToolbox writes them
start <- as.POSIXct("2027-01-25 08:00", tz = "UTC") + runif(n, 0, 21 * 86400)
mins <- pmax(8, rnorm(n, 20, 5))
X <- data.frame(`_uuid` = replicate(n, paste(sample(c(letters, 0:9), 12, TRUE), collapse = "")),
                start = format(start, "%Y-%m-%dT%H:%M:%S"), end = format(start + mins * 60, "%Y-%m-%dT%H:%M:%S"),
                consent1 = "yes", consent2 = "yes", consent3 = "yes", consent4 = "yes", consent5 = "yes",
                role = L$role, age_band = sample(c("18-24", "25-34", "35-44", "45+"), n, TRUE, c(.5, .25, .15, .1)),
                device = L$device, prior_training = sample(c("yes", "no"), n, TRUE), pilot_taken = "no",
                form_order = L$form_order, arm = L$arm, profile_key = L$profile_key, module_id = L$module_id,
                train_seconds = round(pmax(120, rnorm(n, 540, 120))), resp, att1 = "legitimate", att2 = "phishing",
                check.names = FALSE, stringsAsFactors = FALSE)
for (q in paste0("q", 1:6)) X[[q]] <- pmin(5, pmax(1, round(rnorm(n, 4, 0.8))))

# ---- 5. Plant the problems the screening rules must catch (demo only)
bad <- S$n_bad; idx <- sample(seq_len(n), sum(bad)); k <- cumsum(c(0, bad))
X$consent3[idx[(k[1] + 1):k[2]]] <- "no"
X$att1[idx[(k[2] + 1):k[3]]] <- "phishing"; X$att2[idx[(k[2] + 1):k[3]]] <- "legitimate"
sp <- idx[(k[3] + 1):k[4]]
X$end[sp] <- format(as.POSIXct(X$start[sp], format = "%Y-%m-%dT%H:%M:%S", tz = "UTC") + 240, "%Y-%m-%dT%H:%M:%S")
X$train_seconds[sp] <- 40
X[idx[(k[4] + 1):k[5]], grep("^resp_", names(X))] <- "phishing"
X$pilot_taken[sample(setdiff(seq_len(n), idx), 2)] <- "yes"
dups <- X[idx[(k[5] + 1):k[6]], ]
dups$`_uuid` <- replicate(nrow(dups), paste(sample(c(letters, 0:9), 12, TRUE), collapse = ""))
X <- rbind(X, dups)
write.csv(X, SETTINGS$paths$rehearsal_export, row.names = FALSE)

# ---- 6. Expert panel (7 experts x 30 drafts) and two-rater cue counts on the 24 kept emails
E <- expand.grid(expert = sprintf("X%d", 1:7), draft_id = sprintf("d%02d", 1:30), stringsAsFactors = FALSE)
q_draft <- rnorm(30, 3.2, 0.5)
E$realism <- pmin(4, pmax(1, round(q_draft[as.integer(substr(E$draft_id, 2, 3))] + rnorm(nrow(E), 0, 0.6))))
E$label_agree <- ifelse(runif(nrow(E)) < 0.92, "yes", "no")
write.csv(E, SETTINGS$paths$experts_rehears, row.names = FALSE)
CC <- do.call(rbind, lapply(c("R1", "R2"), function(r) {
  m <- as.matrix(cb[, paste0("cue_", cats)])
  data.frame(rater = r, email_id = rep(cb$email_id, length(cats)), category = rep(cats, each = nrow(cb)),
             count = pmax(0L, as.vector(m) + sample(-1:1, length(m), TRUE, c(.1, .8, .1))))
}))
write.csv(CC, "03_data/rehearsal/REHEARSAL_cue_counts.csv", row.names = FALSE)

say("REHEARSAL data written: ", nrow(X), " export rows (", n, " learners + ", nrow(dups), " duplicates), 24 emails, ",
    nrow(E), " expert ratings.")
say("Next: Rscript 04_analysis/02_import_clean.R")
