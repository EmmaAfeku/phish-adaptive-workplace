# generate_library.R: writes the training library BEFORE any participant takes part.
# 10 generic module sets + 96 adaptive module sets (32 error profiles x 3 variants).
# Only cue-category labels enter the prompts. No participant data and no campus email text go to any AI service.
#
# Dry run (default, no API, no cost): assembles every prompt into 03_library/assembled/
#   Rscript 03_library/generate_library.R
# Real generation (small API credits; any OpenAI-compatible endpoint, including open-weight providers):
#   export LLM_API_KEY=...            (never type the key into a script or notebook cell)
#   export LLM_BASE_URL=https://...   (CHECK: your provider's base URL)
#   export LLM_MODEL=...              (CHECK: the model name you were approved to use)
#   export LLM_USD_PER_1K_IN=... LLM_USD_PER_1K_OUT=...   (CHECK: from the provider's price page)
#   Rscript 03_library/generate_library.R --generate
source("04_analysis/settings.R"); source("04_analysis/functions.R")
args <- commandArgs(trailingOnly = TRUE); generate <- "--generate" %in% args
cats <- SETTINGS$design$cue_categories
desc <- read.csv("03_library/cue_descriptions.csv", stringsAsFactors = FALSE)
block <- paste(readLines("03_library/missed_cues_block.txt"), collapse = "\n")
local_ctx <- paste(readLines("03_library/local_context.txt"), collapse = "\n")

read_prompt <- function(f, standin) if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = "\n") else standin
sys_p <- read_prompt("03_library/prompts/system.txt",
  "STAND-IN SYSTEM PROMPT. Paste the baseline developer prompt here (see prompts/README.md).\n[PERSONALIZATION REQUIREMENTS]")
mods <- vapply(1:5, function(i) read_prompt(sprintf("03_library/prompts/module_%d.txt", i),
  sprintf("STAND-IN MODULE %d PROMPT. Paste the baseline module prompt here.", i)), "")
standin <- !file.exists("03_library/prompts/system.txt")
if (standin) say("Using STAND-IN prompts. Paste the baseline prompts before real generation (03_library/prompts/README.md).")

# Profiles: 32 keys
keys <- all_profile_keys(cats)
prof <- data.frame(profile_key = keys, cue_part = sub("\\|.*", "", keys), fa = grepl("\\|FA$", keys))
write.csv(prof, "03_library/profiles.csv", row.names = FALSE)

fill_block <- function(key) {
  cue_part <- sub("\\|.*", "", key); fa <- grepl("\\|FA$", key)
  cue_list <- if (cue_part == "none") "none" else {
    cs <- strsplit(cue_part, "+", fixed = TRUE)[[1]]
    paste(sprintf("%s (%s)", cs, desc$description[match(cs, desc$category)]), collapse = "; ")  # list inside the prompt only
  }
  fa_line <- if (fa) "The learner also marked a genuine email as phishing. Include one genuine email and explain the signs that show it is safe." else ""
  if (cue_part == "none") fa_line <- paste("The learner missed no phishing email. Give balanced practice across all cue types.", fa_line)
  gsub("{FA_LINE}", fa_line, gsub("{CUE_LIST}", cue_list, block, fixed = TRUE), fixed = TRUE)
}
sets <- rbind(data.frame(set_id = sprintf("generic|v%02d", 1:10), arm = "generic", profile_key = NA, variant = 1:10),
              do.call(rbind, lapply(keys, function(k) data.frame(set_id = sprintf("adaptive|%s|v%d", k, 1:3),
                                                                 arm = "adaptive", profile_key = k, variant = 1:3))))
dir.create("03_library/assembled", showWarnings = FALSE); dir.create("03_library/modules", showWarnings = FALSE)
safe <- function(x) gsub("[|+]", "_", x)

call_llm <- function(messages) {
  if (!requireNamespace("httr2", quietly = TRUE)) stop("Install httr2 for real generation.", call. = FALSE)
  key <- Sys.getenv("LLM_API_KEY"); if (key == "") stop("Set LLM_API_KEY as an environment variable.", call. = FALSE)
  base <- Sys.getenv("LLM_BASE_URL"); model <- Sys.getenv("LLM_MODEL")
  if (base == "" || model == "") stop("Set LLM_BASE_URL and LLM_MODEL (CHECK with your supervisor).", call. = FALSE)
  resp <- httr2::request(paste0(base, "/chat/completions")) |> httr2::req_auth_bearer_token(key) |>
    httr2::req_body_json(list(model = model, messages = messages)) |> httr2::req_retry(max_tries = 3) |> httr2::req_perform()
  j <- httr2::resp_body_json(resp)
  list(text = j$choices[[1]]$message$content, tin = j$usage$prompt_tokens, tout = j$usage$completion_tokens)
}

log <- list()
for (i in seq_len(nrow(sets))) {
  s <- sets[i, ]
  personal <- if (s$arm == "adaptive") fill_block(s$profile_key) else ""
  system_text <- paste(gsub("[PERSONALIZATION REQUIREMENTS]", personal, sys_p, fixed = TRUE), local_ctx, sep = "\n\n")
  if (!generate) {
    writeLines(c(system_text, "", paste0("--- module ", 1:5, " ---\n", mods)), file.path("03_library/assembled", paste0(safe(s$set_id), ".txt")))
    next
  }
  messages <- list(list(role = "system", content = system_text)); out <- character(5); tin <- tout <- 0
  for (m in 1:5) {
    messages[[length(messages) + 1]] <- list(role = "user", content = mods[m])
    r <- call_llm(messages); out[m] <- r$text; tin <- tin + r$tin; tout <- tout + r$tout
    messages[[length(messages) + 1]] <- list(role = "assistant", content = r$text)
  }
  for (m in 1:5) writeLines(out[m], file.path("03_library/modules", sprintf("%s_module%d.html", safe(s$set_id), m)))
  usd <- tin / 1000 * as.numeric(Sys.getenv("LLM_USD_PER_1K_IN", NA)) + tout / 1000 * as.numeric(Sys.getenv("LLM_USD_PER_1K_OUT", NA))
  log[[length(log) + 1]] <- data.frame(set_id = s$set_id, arm = s$arm, model = Sys.getenv("LLM_MODEL"), tokens_in = tin,
                                       tokens_out = tout, usd = usd, time = format(Sys.time()))
  say("generated ", s$set_id)
}
if (generate) write.csv(do.call(rbind, log), "03_library/generation_log.csv", row.names = FALSE)
say(if (generate) "Generated " else "Dry run: assembled prompts for ", nrow(sets), " module sets (",
    sum(sets$arm == "generic"), " generic, ", sum(sets$arm == "adaptive"), " adaptive) and wrote 03_library/profiles.csv.")
say("Next: check the library with two raters on a 20% sample (Appendix A, section A8).")
