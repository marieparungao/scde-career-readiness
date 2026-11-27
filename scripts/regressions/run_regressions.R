# ============================================================
# RUN ALL REGRESSION ANALYSES
# Run from the R project root.
# Requires an up-to-date career_readiness_master.csv.
# ============================================================

master_file <- "data/processed/career_readiness_master.csv"

if (!file.exists(master_file)) {
  stop(
    "Master dataset not found. Open the R project ",
    "and run the data-construction scripts first."
  )
}

# Original linear regressions and diagnostics
source("scripts/regressions/09_regressions.R")

# Fractional logit and matching-sample linear comparisons
source("scripts/regressions/10_fractional_logit.R")

# Updated fractional-logit tables and figures
source("scripts/regressions/11_fractional_logit_tables_figures.R")

cat("\nAll regression analyses and figures completed.\n")