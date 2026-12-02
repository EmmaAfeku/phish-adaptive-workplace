# Error-adaptive versus generic LLM-written phishing training at KNUST

Code and materials for an MSc study: a randomised online task in which adult students and staff judge
phishing and genuine emails before and after about 10 minutes of training written by a language model.
One arm gets generic training. The other gets training written for the cue types each learner missed.
The study rebuilds Greco et al. (2025) first, from its open data.

**Start with Appendix A: Testbed Guide.** It walks you through setup and the first demo run.
The Survey Kit explains how to build, pilot and launch the KoboToolbox form (`02_instrument/`).

## Quick start

```bash
Rscript 04_analysis/00_check_env.R   # checks R and packages
Rscript tests/run_tests.R            # checks the scoring, consent and screening rules
Rscript run_demo.R                   # whole pipeline on REHEARSAL data (about 30 seconds)
```

To add the baseline rebuild to the demo, download the figshare package
(https://doi.org/10.6084/m9.figshare.30664793, version 2), unzip it and run
`BASELINE_DIR=/path/to/unzipped Rscript run_demo.R`.

## Step table

| Step | Script | What it does | Feeds | RQ / H |
|---|---|---|---|---|
| 0 | `04_analysis/00_check_env.R` | R version, packages, memory | - | - |
| 1 | `04_analysis/01_rehearsal_data.R` | Simulated export, codebook and expert ratings (REHEARSAL) | demo only | - |
| 2 | `04_analysis/02_import_clean.R` | Consent rule first, name checks, profile fidelity, trial-level file | all | - |
| 3 | `04_analysis/03_screening.R` | Pilot, attention, duplicates, speed, dwell, straight-lining, integrity report | Table 1 (flow) | - |
| 4 | `04_analysis/04_measurement.R` | KR-20, form equivalence, ceiling, I-CVI, cue-count ICC | Methods tables | - |
| 5 | `04_analysis/05_structural.R` | Descriptives, benchmark mixed ANOVA, ANCOVA, transfer gap, main GLMM, false-alarm check | Tables 2b, 3, 4, 4b, 4c | RQ1, RQ2, H1, H2 |
| 6 | `04_analysis/06_options.R` | Matched-cue test, per-protocol refit. `ANALYSIS_OPTION=sdt` adds the probit model and Bayes | Table 4d | H3 |
| 7 | `04_analysis/07_figures.R` | Figures 2 to 4 | Figures 2-4 | RQ1, RQ2 |
| 8 | `04_analysis/08_rebuild_baseline.R` | Rebuild of the baseline's open data, replication log | Table 2 | RQ2 |
| 9 | `04_analysis/09_cost_table.R` | Minutes, cost per learner, cost per extra correct judgement | Table 5 | RQ3 |
| L | `03_library/generate_library.R` | Builds the 10 generic and 96 adaptive module sets (dry run by default) | Training | - |
| F | `02_instrument/build_xlsform.R` | Builds the KoboToolbox form and `modules.csv` from `survey_items.csv` and the codebook | Data collection | - |
| T | `tests/make_profile_cases.R` + `tests/check_form_logic.py` | Checks that the form computes the same error profile as R (3000 patterns) | Fidelity | H3 |

Every setting is in `04_analysis/settings.R`. Real runs use `RUN_MODE=real`.

## Rules

- Never commit raw exports, consent records, letters, keys or the branded email set. `.gitignore` blocks them.
- No participant answers, rater notes or campus emails go to any AI service. Only cue-category labels enter the generator.
- Never invent, copy, top up or edit a response. Clean data in code, never by hand.
- Files marked REHEARSAL are demo output. They are never reported.
- The repository is public while you build and analyse, private once results are final, and public again
  (with a Zenodo release) when the editor asks or at acceptance.

## Licences and credit

Code: MIT (see LICENSE). Codebook, library and de-branded emails: CC BY 4.0 when released.
Baseline data and prompts: Greco et al. (2025), figshare, CC BY 4.0. They are fetched at run time and not stored here.
