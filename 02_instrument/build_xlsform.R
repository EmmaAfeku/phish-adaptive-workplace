# build_xlsform.R: writes the KoboToolbox form (XLSForm) from one item table and the email codebook.
# The form and the analysis code then share one source, so the adaptive logic cannot drift.
# Run from the repository root:  Rscript 02_instrument/build_xlsform.R
# Inputs : 02_instrument/survey_items.csv, 02_instrument/survey_choices.csv,
#          the email codebook (real if present, else the REHEARSAL codebook),
#          03_library/modules/*.html (if the library has been generated; else stand-in text).
# Outputs (02_instrument/branded/, never pushed):
#          kobo_form.xlsx (or REHEARSAL_kobo_form.xlsx), modules.csv (form media), MEDIA_CHECKLIST.txt
# Check the output:  pip install pyxform  then  xls2xform 02_instrument/branded/kobo_form.xlsx /tmp/form.xml
source("04_analysis/settings.R"); source("04_analysis/functions.R")
cats <- SETTINGS$design$cue_categories; k <- SETTINGS$design$top_k_missed
if (k != 2) stop("The form logic is written for the top 2 missed categories.", call. = FALSE)

real <- file.exists(SETTINGS$paths$codebook_real)
cb_path <- if (real) SETTINGS$paths$codebook_real else SETTINGS$paths$codebook_rehears
if (!file.exists(cb_path)) stop("No codebook. Run 04_analysis/01_rehearsal_data.R first, or build ",
                                SETTINGS$paths$codebook_real, ".", call. = FALSE)
cb <- read.csv(cb_path, stringsAsFactors = FALSE)
if (nrow(cb) != SETTINGS$design$n_emails) stop("Codebook must hold 24 emails.", call. = FALSE)
items <- read.csv("02_instrument/survey_items.csv", stringsAsFactors = FALSE)
choices <- read.csv("02_instrument/survey_choices.csv", stringsAsFactors = FALSE, check.names = FALSE)
out_dir <- "02_instrument/branded"; dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
tag <- if (real) "" else "REHEARSAL_"

rows <- list()
add <- function(type, name = "", label = "", required = "", relevant = "", calculation = "",
                trigger = "", constraint = "", constraint_message = "", appearance = "", image = "", hint = "") {
  rows[[length(rows) + 1]] <<- data.frame(type = type, name = name, `label::English (en)` = label,
    `hint::English (en)` = hint, required = required, relevant = relevant, calculation = calculation,
    trigger = trigger, constraint = constraint, `constraint_message::English (en)` = constraint_message,
    appearance = appearance, `media::image::English (en)` = image, check.names = FALSE, stringsAsFactors = FALSE)
}
item <- function(code, relevant = "") {
  r <- items[items$item_code == code, ]
  add(r$type, r$item_code, r$label, required = ifelse(r$required == "yes", "yes", ""), relevant = relevant)
}
sec <- function(s) items$item_code[items$section == s]
ok <- "${consented} = 'yes'"

# ---- Metadata and consent
add("start", "start"); add("end", "end")
for (code in c(sec("info"), sec("consent"))) item(code)
add("calculate", "consented", calculation = paste0("if(", paste(sprintf("${consent%d} = 'yes'", 1:5), collapse = " and "), ", 'yes', 'no')"))
item("stop_note", relevant = "${consent5} != '' and ${consented} = 'no'")

# ---- Part A: background
add("begin_group", "background", "Part A", relevant = ok)
for (code in sec("background")) item(code)
add("end_group")

# ---- Random form order (A first or B first)
add("calculate", "form_order", calculation = "once(if(random() < 0.5, 'A_first', 'B_first'))")

# Display order within each form: the codebook's `position` column (1-12) if present,
# else a fixed shuffle from the project seed, so phishing and genuine emails are mixed.
display_order <- function(f) {
  ids <- cb$email_id[cb$form == f]
  if ("position" %in% names(cb)) return(ids[order(cb$position[cb$form == f])])
  set.seed(SETTINGS$seed + match(f, c("A", "B"))); sample(ids)
}
ORDER <- list(A = display_order("A"), B = display_order("B"))
email_q <- function(phase, e, pos) {
  form <- cb$form[cb$email_id == e]
  shown <- if (phase == "pre") ifelse(form == "A", "A_first", "B_first") else ifelse(form == "A", "B_first", "A_first")
  add("select_one pl", paste0(phase, "_", e), sprintf("**Email %d of 12.** Is this email phishing or legitimate?", pos),
      required = "yes", relevant = sprintf("${form_order} = '%s'", shown), image = paste0(e, ".png"),
      appearance = "horizontal")
}
email_block <- function(phase, att) {
  add("begin_group", phase, if (phase == "pre") "**Part B.** Before the training" else "**Part D.** After the training",
      relevant = if (phase == "pre") ok else paste(ok, "and ${train_done} != ''"))
  item(paste0(phase, "_intro"))
  for (f in c("A", "B")) for (j in 1:6) email_q(phase, ORDER[[f]][j], j)
  item(att)
  for (f in c("A", "B")) for (j in 7:12) email_q(phase, ORDER[[f]][j], j)
  add("end_group")
}
email_block("pre", "att1")

# ---- Error profile from the pre-test (mirrors profile_key() in 04_analysis/functions.R)
phish_ids <- cb$email_id[cb$phish == 1]; genuine_ids <- cb$email_id[cb$phish == 0]
for (ct in cats) {
  terms <- vapply(phish_ids, function(e) {
    n <- cb[cb$email_id == e, paste0("cue_", ct)]
    if (n > 0) sprintf("if(${pre_%s} = 'legitimate', %d, 0)", e, n) else NA_character_
  }, "")
  terms <- terms[!is.na(terms)]
  add("calculate", paste0("m_", ct), calculation = if (length(terms)) paste(terms, collapse = " + ") else "0")
}
add("calculate", "fa", calculation = paste0("if(", paste(sprintf("${pre_%s} = 'phishing'", genuine_ids), collapse = " or "), ", 1, 0)"))
w <- rev(seq_along(cats))                         # tie-break: earlier category in the fixed order wins
for (i in seq_along(cats))
  add("calculate", paste0("sc_", cats[i]), calculation = sprintf("if(${m_%s} > 0, ${m_%s} * 10 + %d, 0)", cats[i], cats[i], w[i]))
for (i in seq_along(cats)) {
  others <- cats[-i]
  add("calculate", paste0("rk_", cats[i]),
      calculation = paste0("1 + ", paste(sprintf("if(${sc_%s} > ${sc_%s}, 1, 0)", others, cats[i]), collapse = " + ")))
}
for (ct in cats)
  add("calculate", paste0("sel_", ct), calculation = sprintf("if(${sc_%s} > 0 and ${rk_%s} <= %d, 1, 0)", ct, ct, k))
add("calculate", "cat_str", calculation = paste0("concat(", paste(sprintf("if(${sel_%s} = 1, '%s+', '')", cats, cats), collapse = ", "), ")"))
add("calculate", "cat_part", calculation = "if(string-length(${cat_str}) = 0, 'none', substr(${cat_str}, 0, string-length(${cat_str}) - 1))")

# ---- Part C: training. Profile, arm and module set are fixed when the learner presses "ready".
last_a <- ORDER$A[12]; last_b <- ORDER$B[12]
add("begin_group", "train", "**Part C.** Training",
    relevant = sprintf("%s and (${pre_%s} != '' or ${pre_%s} != '')", ok, last_a, last_b))
item("train_intro"); item("train_ready")
add("calculate", "arm", calculation = "once(if(random() < 0.5, 'generic', 'adaptive'))")
add("calculate", "var3", calculation = "once(int(random() * 3) + 1)")
add("calculate", "var10", calculation = "once(int(random() * 10) + 1)")
add("calculate", "profile_key", trigger = "${train_ready}",
    calculation = "concat(${cat_part}, '|', if(${fa} = 1, 'FA', 'noFA'))")
add("calculate", "module_id", trigger = "${train_ready}",
    calculation = paste0("if(${arm} = 'generic', concat('generic|v', if(${var10} < 10, concat('0', ${var10}), ${var10})), ",
                         "concat('adaptive|', concat(${cat_part}, '|', if(${fa} = 1, 'FA', 'noFA')), '|v', ${var3}))"))
add("calculate", "t_train_start", trigger = "${train_ready}", calculation = "now()")
for (m in 1:5) {
  add("calculate", paste0("mod", m), calculation = sprintf("pulldata('modules', 'm%d', 'set_id', ${module_id})", m))
  add("note", paste0("show_mod", m), sprintf("**Training part %d of 5**\n\n${mod%d}", m, m), relevant = "${train_ready} != ''")
}
item("train_done", relevant = "${train_ready} != ''")
add("calculate", "t_train_end", trigger = "${train_done}", calculation = "now()")
add("calculate", "train_seconds",
    calculation = "if(${t_train_start} != '' and ${t_train_end} != '', round((decimal-date-time(${t_train_end}) - decimal-date-time(${t_train_start})) * 86400), '')")
add("end_group")

# ---- Part D: post-test, then one response column per email (resp_eXX), as the analysis expects
email_block("post", "att2")
for (e in cb$email_id) add("calculate", paste0("resp_", e), calculation = sprintf("coalesce(${pre_%s}, ${post_%s})", e, e))

# ---- Part E: reactions, then debrief
add("begin_group", "react", "**Part E.** Your view of the training", relevant = paste(ok, "and ${att2} != ''"))
for (code in sec("react")) item(code)
add("end_group")
item("debrief", relevant = paste(ok, "and ${q6} != ''"))

survey <- do.call(rbind, rows)
names(choices) <- c("list_name", "name", "label::English (en)")
settings <- data.frame(form_title = paste0(if (real) "" else "REHEARSAL ", "KNUST email judgement study"),
                       form_id = "knust_phish_task", version = format(Sys.time(), "%Y%m%d%H%M"),
                       style = "pages", default_language = "English (en)", check.names = FALSE)

form_file <- file.path(out_dir, paste0(tag, "kobo_form.xlsx"))
writexl::write_xlsx(list(survey = survey, choices = choices, settings = settings), form_file)

# ---- modules.csv: the form looks up module text by set_id (pulldata). Upload it as form media.
safe <- function(x) gsub("[|+]", "_", x)
keys <- all_profile_keys(cats)
set_ids <- c(sprintf("generic|v%02d", 1:10), as.vector(t(outer(keys, 1:3, function(a, b) sprintf("adaptive|%s|v%d", a, b)))))
strip_html <- function(x) { x <- gsub("<br\\s*/?>|</p>|</li>|</h[1-6]>", "\n", x); x <- gsub("<[^>]+>", "", x); trimws(gsub("\n{3,}", "\n\n", x)) }
n_real <- 0
mods <- data.frame(set_id = set_ids, stringsAsFactors = FALSE)
for (m in 1:5) mods[[paste0("m", m)]] <- vapply(set_ids, function(id) {
  f <- file.path("03_library/modules", sprintf("%s_module%d.html", safe(id), m))
  if (file.exists(f)) { n_real <<- n_real + 1; strip_html(paste(readLines(f, warn = FALSE), collapse = "\n")) }
  else sprintf("STAND-IN TEXT for training part %d of set %s. Replace it by generating and checking the library.", m, id)
}, "")
write.csv(mods, file.path(out_dir, "modules.csv"), row.names = FALSE)

writeLines(c("Upload these files as form media in KoboToolbox (Settings > Media) before you deploy:",
             "  modules.csv  (training text, one row per module set)",
             unlist(lapply(c("A", "B"), function(f) sprintf("  %s.png  (form %s, position %d, %s)", ORDER[[f]], f, 1:12,
               ifelse(cb$phish[match(ORDER[[f]], cb$email_id)] == 1, "phishing", "genuine")))),
             "Email images are campus materials. Keep them in 02_instrument/branded/ and never push them."),
           file.path(out_dir, "MEDIA_CHECKLIST.txt"))

say("Wrote ", form_file, " (", nrow(survey), " rows; codebook: ", if (real) "real" else "REHEARSAL", ").")
say("Wrote modules.csv with ", length(set_ids), " module sets (", n_real, " of ", 5 * length(set_ids),
    " module texts from the library; the rest are stand-ins).")
say("Next: check it with  xls2xform ", form_file, " /tmp/form.xml")
