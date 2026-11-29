# Predicting Officially Recorded Cost Overruns in Indian Infrastructure Projects

Course project, CAP 5765 Computational Data Analysis, Florida Polytechnic University (Fall 2026).
Author: Arwed Klein.

Six classical classifiers (logistic regression, LDA, KNN, naive Bayes, decision tree, random forest)
predict whether a project's anticipated cost exceeds its originally approved cost, using only
information known at approval. Data: MoSPI Flash Report on Central Sector Infrastructure Projects
costing Rs. 150 crore and above, May 2024 (Annexure XVIII, PDF pages 466-574, 1,817 projects).
The monthly Flash Reports are published by MoSPI's Infrastructure and Project Monitoring Division
(https://www.mospi.gov.in, publications and reports). The May 2024 file used
here is `FlashReport_May_2024.pdf`.

## Files and order

Run everything from the project folder (the folder that contains `pipeline/`).
After step 1, `Rscript pipeline/run_all.R` runs steps 2-8 in order (about 20 minutes), saves each
script's printed output in `pipeline/` (file names in the last column), and writes `sessionInfo.txt`.

| Step | Script | What it does | Main output | Printed output |
|---|---|---|---|---|
| 1 | `parse_annex18_fixed.py` (Python, pdfplumber) | Extracts the project table from the PDF | `projects_raw.csv` | - |
| 2 | `02_clean_and_label.R` | Cleans dates and costs, builds features and both labels, checks costs against the printed overrun | `projects_clean.csv` | `validation_report.txt` |
| 3 | `03_audit.R` | Audit of what the overrun label measures (Table I) | - | `audit_report.txt` |
| 4 | `04_baseline_eda.R` | Overrun share by approval year (Fig. 1); its logistic baseline is the early version from the first checkpoint (old 57/43 time split), superseded by `05_models.R` | `fig_overrun_by_year.pdf` | `output_04_baseline_eda.txt` |
| 5 | `06_eda.R` | Descriptive table, sector and cost/duration figures (Table II, Figs. 2-3) | `fig_sector.pdf`, `fig_cost_duration.pdf` | `output_06_eda.txt` |
| 6 | `05_models.R` | Six models on random and chronological split, threshold choice, confusion matrices, ablation, cohorts, near-complete check, checks without the 12 tiny overruns and the 4 projects below Rs. 150 crore, error analysis by sector and state (Tables IV-VIII, XI, XII, Fig. 4) | `results_*.csv`, `fig_models.pdf` | `output_05_models.txt` |
| 7 | `07_three_class.R` | No / small / large overrun, with and without approval year (Table IX) | `results_three_class*.csv` | `output_07_three_class.txt` |
| 8 | `08_state_split.R` | Cross-validation grouped by state (Table X) | `results_state_split.csv` | `output_08_state_split.txt` |

`00_functions.R` holds the shared functions (metrics, preprocessing, classifiers, tuning protocol) and is
sourced by `05_models.R`, `07_three_class.R` and `08_state_split.R`.

Example: `Rscript pipeline/05_models.R` (default paths: `pipeline/projects_clean.csv`, output to `pipeline/`).
Runtime: about 8 minutes each for `05_models.R` and `08_state_split.R`, under a minute for the others.

## Requirements

- R 4.5.3 (results also run on R 4.3; small differences in the random forest are possible)
- Packages shipped with R: `class`, `MASS`, `rpart`, `nnet`
- From CRAN: `install.packages(c("e1071", "randomForest"))`
- Step 1 only: Python 3 with `pdfplumber`
- Seed: 42 throughout
- Exact versions used for the report: `sessionInfo.txt`
