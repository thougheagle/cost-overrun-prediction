# Predicting Cost Overrun Risk in Infrastructure Projects Using Classical Machine Learning

Course project for CAP 5765 Computational Data Analysis, Florida Polytechnic University (Fall 2026).
Author: Arwed Klein

Six classical classifiers (logistic regression, LDA, KNN, naive Bayes, decision tree, random forest)
predict whether an Indian central-sector infrastructure project overruns its originally approved cost,
using only information available at approval (cost, sector, state, approval year, planned duration).

## Data

Source: MoSPI, *Flash Report on Central Sector Infrastructure Projects Costing Rs. 150 Crore and Above*,
May 2024, Annexure XVIII (1,817 projects). Published under the Government Open Data License - India.
The report PDF itself is not included; download it from the MoSPI website.

## Pipeline (run from the repository root)

| Step | Script | Output |
|---|---|---|
| 1 | `python pipeline/parse_annex18_fixed.py FlashReport_May_2024.pdf pipeline/projects_raw.csv` | table extracted from the PDF |
| 2 | `Rscript pipeline/02_clean_and_label.R` | `projects_clean.csv`, `validation_report.txt` |
| 3 | `Rscript pipeline/03_audit.R` | `audit_report.txt` (label audit) |
| 4 | `Rscript pipeline/04_baseline_eda.R` | `fig_overrun_by_year.pdf`, first baseline |
| 5 | `Rscript pipeline/05_models.R` | main results, ablation, cohorts, near-complete check, `fig_models.pdf` |
| 6 | `Rscript pipeline/06_eda.R` | `fig_sector.pdf`, `fig_cost_duration.pdf` |
| 7 | `Rscript pipeline/07_three_class.R` | three-class results |

Step 1 needs Python with `pdfplumber`. Steps 2-4 and 6 use base R only. Steps 5 and 7 also use
`class`, `MASS`, `nnet`, `rpart` (shipped with R) and `e1071`, `randomForest`
(`install.packages(c("e1071", "randomForest"))`). Results in the report: R 4.5.3, seed 42.

## Report

`report/checkpoint2_Arwed_Klein.pdf` (Checkpoint II, IEEE format) and its LaTeX source.
