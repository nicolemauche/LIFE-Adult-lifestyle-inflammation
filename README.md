# R analysis scripts

**Physical Activity and Diet in Relation to Inflammation, Sleep Quality, and Depressive Symptoms in Older Adults: Findings from the LIFE-Adult Study**

This repository contains the R scripts used for the analyses reported in the article. It contains no participant data.

## Data access

The analyses use data from the LIFE-Adult Study. Because of participant consent and data protection restrictions, these data cannot be shared publicly. Qualified researchers can apply for access to LIFE – Leipzig Research Centre for Civilization Diseases, Leipzig University; access requires an approved project agreement.

Script 01 expects the following LIFE-Adult source files in the working directory:

- `PV0906_datajoin_adult.xlsx`: project data export (questionnaires, laboratory values, covariates)
- `PV0906_D00120_NODUP_final.csv`: alcohol intake
- `20260812_PV906_T01408.csv`: accelerometry (daily activity)

Script 09 additionally reads `PV0906_datajoin_adult.xlsx` directly to rescore the depression measures without sleep items.

## Running the analyses

Set the working directory to the folder containing the scripts and source files, then run `00_run_all.R`. Alternatively, run the scripts one at a time in numerical order and check the console output after each script. Script 01 creates the analysis dataset (`final_analysis_variables_R.csv`) that all later scripts read.

Bootstrap analyses use 5,000 resamples with `set.seed(1234)`.

| Script | Content | Article |
|---|---|---|
| 01_build_final_dataset.R | Person-level analysis dataset; scoring of IDS-SR, CES-D, PSQI, dietary score; accelerometry, biomarker and covariate preparation | Section 2 |
| 02_descriptives_table1.R | Sample characteristics | Table 1 |
| 03_staged_regressions_FDR.R | Models 1–3 and Benjamini–Hochberg FDR correction | Table 2, Table S1 |
| 04_CESD_and_sensitivities.R | CES-D outcome, LIFE-ES dietary score, ≥5 accelerometry days | Tables S2, S3 |
| 05_inflammatory_mediation.R | Indirect effects through IL-6 and hsCRP | Table 3 |
| 06_PSQI_exploratory_models.R | Exploratory PSQI mediation, moderation and moderated mediation | Table 3, Table S4 |
| 07_final_sensitivity_models.R | Strict PSQI scoring, sleep efficiency >100%, hsCRP ≤10 mg/L, IL-6 reporting limit, ≥5-day indirect effects | Tables S3, S5, S6 |
| 08_manuscript_addendum.R | Same-sample Model 2, LIFE-ES indirect effects, strict-PSQI moderation, correlations | Tables S1–S3, S5 |
| 09_sleep_item_sensitivity.R | PSQI indirect effects with depression scores excluding sleep items (post hoc) | Table S5, Panel E |

## Software

The scripts were tested with R 4.6.1 on Windows 11. Package versions: readxl 1.6.0, dplyr 1.2.1, tidyr 1.3.2, and openxlsx 4.2.9. `00_run_all.R` prints the full session information.

## Licence

No license is specified for this code; all rights are reserved by the authors. For reuse, please contact the corresponding author, Nicole Mauche, Department of Psychiatry and Psychotherapy, University of Leipzig Medical Center.
