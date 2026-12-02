# 09_cost_table.R: the decision table for UITS (RQ3, Table 5): minutes, cost per learner and
# cost per extra correct detection. Costs stay "CHECK" until you fill them in settings.R.
# Run: Rscript 04_analysis/09_cost_table.R
source("04_analysis/settings.R"); source("04_analysis/functions.R")
X <- read.csv(file.path(SETTINGS$paths$clean, "respondents_screened.csv"), stringsAsFactors = FALSE)
X <- X[X$set_itt, ]
pts_file <- file.path(SETTINGS$paths$tables, paste0(if (SETTINGS$mode == "rehearsal") "REHEARSAL_" else "", "table4b_points_at_post.csv"))
pts <- read.csv(pts_file)
C <- SETTINGS$cost
mins <- tapply(X$train_seconds, X$arm, median) / 60
gen_per_learner <- c(generic = C$generation_usd_generic, adaptive = C$generation_usd_adaptive) / C$learners_per_year
time_cost <- mins * C$learner_hour_value_usd / 60
extra_per_100 <- pts$estimate * 12    # extra correct judgements per 100 learners on a 12-email test
cost_diff <- (gen_per_learner["adaptive"] + time_cost["adaptive"]) - (gen_per_learner["generic"] + time_cost["generic"])
fmt <- function(x) ifelse(is.na(x), "CHECK (fill settings.R)", sprintf("%.3f", x))
tab <- data.frame(
  item = c("Median training minutes", "Generation cost per learner (USD)", "Learner time cost (USD)",
           "Extra correct judgements per 100 learners (adaptive vs generic, 95% CI)", "Extra cost per extra correct judgement (USD)",
           "Deploy rule (6 points, CI above zero)"),
  generic = c(sprintf("%.1f", mins["generic"]), fmt(gen_per_learner["generic"]), fmt(time_cost["generic"]), "reference", "reference", ""),
  adaptive = c(sprintf("%.1f", mins["adaptive"]), fmt(gen_per_learner["adaptive"]), fmt(time_cost["adaptive"]),
               sprintf("%.0f (%.0f to %.0f)", extra_per_100, pts$lo * 12, pts$hi * 12),
               fmt(cost_diff / (extra_per_100 / 100)), pts$decision))
write_tab(tab, "table5_uits_decision")
print(tab, row.names = FALSE)
say("Decision table done. The pipeline is complete.")
