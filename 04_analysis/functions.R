# functions.R: shared helpers. Tests in tests/testthat check every rule here.

say <- function(...) cat("[", format(Sys.time(), "%H:%M:%S"), "] ", ..., "\n", sep = "")

is_yes <- function(x) tolower(trimws(as.character(x))) %in% c("yes", "true", "1", "y")

# Rule 0: consent first. Refuse a partial set of consent columns. Keep rows with every box ticked.
apply_consent_rule <- function(df, consent_cols) {
  present <- consent_cols %in% names(df)
  if (!all(present))
    stop("Consent columns incomplete. Missing: ", paste(consent_cols[!present], collapse = ", "),
         ". Fix the export or the codebook names before any analysis.", call. = FALSE)
  ok <- Reduce(`&`, lapply(consent_cols, function(cn) is_yes(df[[cn]])))
  attr_drop <- sum(!ok)
  out <- df[ok, , drop = FALSE]
  attr(out, "dropped_no_consent") <- attr_drop
  out
}

# Confusion counts and metrics for one learner and one phase (micro scores).
score_block <- function(said_phish, phish) {
  hits <- sum(said_phish & phish); misses <- sum(!said_phish & phish)
  fa <- sum(said_phish & !phish);  cr <- sum(!said_phish & !phish)
  recall <- if ((hits + misses) > 0) hits / (hits + misses) else NA_real_
  fa_rate <- if ((fa + cr) > 0) fa / (fa + cr) else NA_real_
  precision <- if ((hits + fa) > 0) hits / (hits + fa) else NA_real_
  f1 <- if (is.na(precision) || (precision + recall) == 0) 0 else 2 * precision * recall / (precision + recall)
  c(hits = hits, misses = misses, fa = fa, cr = cr, recall = recall, fa_rate = fa_rate,
    accuracy = (hits + cr) / length(phish), f1 = f1)
}

# Error profile after the pre-test: top-k cue categories in missed phishing emails + false-alarm flag.
# Key format: "none|noFA", "technical|FA", "technical+tactics|noFA" (categories in fixed order).
profile_key <- function(missed_ids, false_alarm, codebook, cats, k = 2) {
  if (length(missed_ids) == 0) top <- character(0) else {
    sums <- colSums(codebook[codebook$email_id %in% missed_ids, paste0("cue_", cats), drop = FALSE])
    names(sums) <- cats
    sums <- sums[sums > 0]
    top <- if (length(sums) == 0) character(0) else
      names(sums)[order(-sums, match(names(sums), cats))][seq_len(min(k, length(sums)))]
  }
  top <- cats[cats %in% top]                      # fixed order makes keys unique
  paste0(if (length(top) == 0) "none" else paste(top, collapse = "+"), "|", if (false_alarm) "FA" else "noFA")
}

all_profile_keys <- function(cats) {
  singles <- cats; pairs <- apply(combn(cats, 2), 2, paste, collapse = "+")
  base <- c("none", singles, pairs)
  as.vector(t(outer(base, c("FA", "noFA"), paste, sep = "|")))
}

# Does a phishing email carry one of the learner's missed categories? Genuine emails are never "matched".
matched_flag <- function(email_row, key, cats) {
  if (!isTRUE(as.logical(email_row$phish))) return(0L)
  cat_part <- strsplit(key, "|", fixed = TRUE)[[1]][1]
  if (cat_part == "none") return(0L)
  missed <- strsplit(cat_part, "+", fixed = TRUE)[[1]]
  as.integer(any(unlist(email_row[paste0("cue_", missed)]) > 0))
}

# Wide export (one row per respondent) -> long trials (one row per respondent x email).
to_long <- function(resp, codebook, cats) {
  rows <- vector("list", nrow(resp))
  for (i in seq_len(nrow(resp))) {
    r <- resp[i, ]
    pre_form <- if (r$form_order == "A_first") "A" else "B"
    cb <- codebook
    cb$phase <- ifelse(cb$form == pre_form, "pre", "post")
    cb$response <- unlist(r[paste0("resp_", cb$email_id)])
    cb$said_phish <- as.integer(tolower(cb$response) == "phishing")
    cb$correct <- as.integer(cb$said_phish == cb$phish)
    cb$matched <- vapply(seq_len(nrow(cb)), function(j) matched_flag(cb[j, ], r$profile_key, cats), 1L)
    cb$id <- r$id; cb$arm <- r$arm; cb$role <- r$role; cb$device <- r$device; cb$form_order <- r$form_order
    rows[[i]] <- cb
  }
  out <- do.call(rbind, rows)
  out$post <- as.integer(out$phase == "post")
  out$adaptive <- as.integer(out$arm == "adaptive")
  out
}

# Recompute the profile from the pre-test answers (fidelity check against what the form served).
recompute_profile <- function(resp_row, codebook, cats, k) {
  pre_form <- if (resp_row$form_order == "A_first") "A" else "B"
  pre <- codebook[codebook$form == pre_form, ]
  said <- tolower(unlist(resp_row[paste0("resp_", pre$email_id)])) == "phishing"
  missed <- pre$email_id[pre$phish == 1 & !said]
  fa <- any(pre$phish == 0 & said)
  profile_key(missed, fa, codebook, cats, k)
}

# Read a KoboToolbox CSV export. Kobo may use ";" or "," and may prefix names with group paths
# ("pre/pre_e01"). Both are handled here so nobody edits the raw file by hand.
read_export <- function(path) {
  first <- readLines(path, n = 1, warn = FALSE)
  sep <- if (lengths(regmatches(first, gregexpr(";", first))) > lengths(regmatches(first, gregexpr(",", first)))) ";" else ","
  X <- read.csv(path, sep = sep, check.names = FALSE, stringsAsFactors = FALSE)
  names(X) <- sub("^.*/", "", names(X))
  X
}

# HC3 robust confidence interval for one lm coefficient.
hc3_ci <- function(fit, term, level = 0.95) {
  v <- sandwich::vcovHC(fit, type = "HC3")
  est <- coef(fit)[term]; se <- sqrt(v[term, term]); z <- qnorm(1 - (1 - level) / 2)
  c(estimate = unname(est), se = se, lo = unname(est - z * se), hi = unname(est + z * se),
    p = 2 * pnorm(-abs(est / se)))
}

watermark <- function() {
  if (SETTINGS$mode == "rehearsal")
    mtext(SETTINGS$watermark, side = 1, line = -1.2, adj = 0.99, cex = 0.7, col = "grey40", font = 3)
}

OLIVE <- "#556B2F"
write_tab <- function(x, name) {
  prefix <- if (SETTINGS$mode == "rehearsal") "REHEARSAL_" else ""
  f <- file.path(SETTINGS$paths$tables, paste0(prefix, name, ".csv"))
  write.csv(x, f, row.names = FALSE); say("wrote ", f); invisible(f)
}
fig_path <- function(name) {
  prefix <- if (SETTINGS$mode == "rehearsal") "REHEARSAL_" else ""
  file.path(SETTINGS$paths$figures, paste0(prefix, name, ".png"))
}
