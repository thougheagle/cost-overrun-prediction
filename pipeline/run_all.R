# run_all.R
# Runs the whole R pipeline in order and saves each script's printed output next to it.
# Run from the project folder (the folder that contains pipeline/):  Rscript pipeline/run_all.R
# Step 1 (parse_annex18_fixed.py, Python) must have produced pipeline/projects_raw.csv beforehand.
# Total runtime: about 20 minutes.

steps <- c("02_clean_and_label.R" = "validation_report.txt",
           "03_audit.R"           = "audit_report.txt",
           "04_baseline_eda.R"    = "output_04_baseline_eda.txt",
           "06_eda.R"             = "output_06_eda.txt",
           "05_models.R"          = "output_05_models.txt",
           "07_three_class.R"     = "output_07_three_class.txt",
           "08_state_split.R"     = "output_08_state_split.txt")
rscript <- file.path(R.home("bin"), "Rscript")
for (s in names(steps)) {
  out <- file.path("pipeline", steps[[s]])
  cat("running", s, "->", out, "\n")
  status <- system2(rscript, file.path("pipeline", s), stdout = out, stderr = out)
  if (status != 0) stop(s, " failed, see ", out)
}

# record the R and package versions used
suppressPackageStartupMessages({
  library(class); library(MASS); library(rpart); library(nnet); library(e1071); library(randomForest)
})
writeLines(capture.output(sessionInfo()), file.path("pipeline", "sessionInfo.txt"))
cat("done; versions in pipeline/sessionInfo.txt\n")
