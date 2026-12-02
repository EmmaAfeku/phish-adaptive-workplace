# 03_screening.R: screening rules (written before data arrive) and the integrity report.
# Order: consent (done in 02), pilot exclusion, attention, duplicates, then flags for speed,
# training dwell and straight-lining (kept in intention-to-treat, removed in per-protocol).
# Run: Rscript 04_analysis/03_screening.R
# Outputs: tables screening_flow, integrity_report; clean files respondents_itt.csv, trials_itt.csv
source("04_analysis/settings.R"); source("04_analysis/functions.R")
sc <- SETTINGS$screening
X <- read.csv(file.path(SETTINGS$paths$clean, "respondents_consented.csv"), check.names = FALSE, stringsAsFactors = FALSE)
T <- read.csv(file.path(SETTINGS$paths$clean, "trials_all.csv"), stringsAsFactors = FALSE)
resp_cols <- grep("^resp_", names(X), value = TRUE)

ts <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
X$minutes <- as.numeric(difftime(ts(X$end), ts(X$start), units = "mins"))
att_ok <- sapply(names(sc$attention_keys), function(a) tolower(X[[a]]) == sc$attention_keys[[a]])
X$att_correct <- rowSums(att_ok)
X$flag_pilot <- is_yes(X$pilot_taken)
X$flag_attention_both <- X$att_correct == 0
answers <- apply(X[, resp_cols], 1, paste, collapse = "")
X$flag_duplicate <- duplicated(paste(answers, X$start, X$role, X$device))
X$flag_speed <- X$minutes < sc$speed_fraction * sc$pilot_median_minutes
X$flag_training <- X$train_seconds < sc$min_training_seconds
X$flag_straight <- apply(X[, resp_cols], 1, function(r) length(unique(tolower(r))) == 1)

flow <- data.frame(step = c("Consented (after rule 0)", "Pilot participants removed", "Failed both attention emails",
                            "Exact duplicates removed", "Intention-to-treat set", "Flagged: speed",
                            "Flagged: training under minimum", "Flagged: straight-lining", "Per-protocol set"))
itt <- !X$flag_pilot & !X$flag_attention_both & !X$flag_duplicate
pp <- itt & !X$flag_speed & !X$flag_training & !X$flag_straight
flow$n <- c(nrow(X), sum(X$flag_pilot), sum(!X$flag_pilot & X$flag_attention_both),
            sum(!X$flag_pilot & !X$flag_attention_both & X$flag_duplicate), sum(itt),
            sum(itt & X$flag_speed), sum(itt & X$flag_training), sum(itt & X$flag_straight), sum(pp))
X$set_itt <- itt; X$set_pp <- pp
write_tab(flow, "table_screening_flow")
print(flow, row.names = FALSE)

# ---- Integrity report: makes copying or invented rows visible (lab rule on data integrity)
day <- format(ts(X$start), "%Y-%m-%d"); hour <- format(ts(X$start), "%H")
A <- (tolower(as.matrix(X[, resp_cols])) == "phishing") * 1
agree <- (A %*% t(A) + (1 - A) %*% t(1 - A)) / ncol(A); diag(agree) <- NA
perfect <- tapply(T$correct, T$id, mean)[X$id] == 1          # all 24 right: identical patterns are expected
near_dup <- apply(agree[!perfect, !perfect, drop = FALSE], 1, max, na.rm = TRUE)
pre_acc <- tapply(T$correct[T$phase == "pre"], T$id[T$phase == "pre"], mean)
post_acc <- tapply(T$correct[T$phase == "post"], T$id[T$phase == "post"], mean)
integrity <- data.frame(
  check = c("Submissions per day (max)", "Submissions in one hour (max)", "Median minutes", "Rows under 8 minutes",
            "Learners with all 24 emails right (excluded from the next three checks)", "Exact duplicate answer patterns",
            "Rows sharing 100% answers with another row", "Rows sharing at least 95% answers with another row", "Straight-lined rows",
            "Failed both attention emails", "Pre-post accuracy correlation (too clean if above .9)"),
  value = c(max(table(day)), max(table(paste(day, hour))), round(median(X$minutes), 1), sum(X$minutes < 8),
            sum(perfect), sum(duplicated(answers[!perfect])), sum(near_dup == 1), sum(near_dup >= .95), sum(X$flag_straight),
            sum(X$flag_attention_both), round(cor(pre_acc, post_acc[names(pre_acc)]), 2)))
write_tab(integrity, "integrity_report")
print(integrity, row.names = FALSE)

write.csv(X, file.path(SETTINGS$paths$clean, "respondents_screened.csv"), row.names = FALSE)
keep <- X$id[X$set_itt]
T$set_pp <- T$id %in% X$id[X$set_pp]
write.csv(T[T$id %in% keep, ], file.path(SETTINGS$paths$clean, "trials_itt.csv"), row.names = FALSE)
say("ITT learners: ", length(keep), " (", sum(X$set_itt & X$arm == "generic"), " generic, ",
    sum(X$set_itt & X$arm == "adaptive"), " adaptive). Next: Rscript 04_analysis/04_measurement.R")
