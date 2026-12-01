# ============================================================
# LIFE-Adult analysis: run all scripts in order
# Set the working directory to the folder that contains these
# scripts and the LIFE-Adult source files (see README.md).
# ============================================================

scripts <- c(
  "01_build_final_dataset.R",
  "02_descriptives_table1.R",
  "03_staged_regressions_FDR.R",
  "04_CESD_and_sensitivities.R",
  "05_inflammatory_mediation.R",
  "06_PSQI_exploratory_models.R",
  "07_final_sensitivity_models.R",
  "08_manuscript_addendum.R",
  "09_sleep_item_sensitivity.R"
)

for (s in scripts) {
  cat("\n==== Running", s, "====\n")
  source(s, echo = FALSE)
}

# Software environment
sessionInfo()
