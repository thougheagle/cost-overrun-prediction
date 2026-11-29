# 08_state_split.R
# Do the models only "know the state"? Cross-validation grouped by state (Table X).
#   The 33 states (incl. "multi state") are split into 5 groups of similar size; each model is trained
#   on 4 groups and tested on the 5th, i.e. on states it has never seen. For comparison, the same
#   protocol is run with ordinary stratified 5-fold CV over all projects.
#   Inside every training part, hyperparameters and threshold are tuned by an inner CV of the same kind:
#   grouped by state for the state scheme (leave one of the 4 training groups out), stratified 5-fold otherwise.
#   Reported: mean ROC-AUC over the 5 test folds with its range; the pooled out-of-fold value is kept in the csv.
#   Input : pipeline/projects_clean.csv
#   Output: printed tables, pipeline/results_state_split.csv
# Usage: Rscript pipeline/08_state_split.R [clean.csv] [output folder]

suppressPackageStartupMessages({
  library(class); library(MASS); library(rpart); library(e1071); library(randomForest)
})
args <- commandArgs(trailingOnly = TRUE)
clean_path <- if (length(args) >= 1) args[1] else "pipeline/projects_clean.csv"
out_dir    <- if (length(args) >= 2) args[2] else "pipeline"
source(if (file.exists("pipeline/00_functions.R")) "pipeline/00_functions.R" else "00_functions.R")

d <- read.csv(clean_path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
m <- d[!is.na(d$label_anticipated) & !is.na(d$approval_year), ]
m$y <- as.integer(m$label_anticipated)
m$t <- m$approval_year + (m$approval_month - 1) / 12

# ---- assign states to 5 groups of similar size (largest state first, always to the smallest group) ----
set.seed(42)
n_state <- sort(table(m$state), decreasing = TRUE)
grp_size <- rep(0, 5); grp_of <- character(0)
for (st in names(n_state)) { g <- which.min(grp_size); grp_of[st] <- g; grp_size[g] <- grp_size[g] + n_state[st] }
m$g_state <- as.integer(grp_of[m$state])
cat("state groups (projects, overruns, overrun share, number of states):\n")
print(data.frame(group = 1:5, projects = as.vector(table(m$g_state)), overruns = as.vector(tapply(m$y, m$g_state, sum)),
                 share = round(as.vector(tapply(m$y, m$g_state, mean)), 3),
                 states = as.vector(table(grp_of))), row.names = FALSE)

# ---- ordinary stratified 5-fold CV over all projects, for comparison ----
set.seed(42)
m$g_random <- integer(nrow(m))
for (cl in 0:1) { i <- which(m$y == cl); m$g_random[i] <- sample(rep(1:5, length.out = length(i))) }

variants <- list(full = character(0), no_year = "approval_year")
res <- list()
for (scheme in c("g_random", "g_state")) for (va in names(variants)) for (mo in models) {
  p <- numeric(nrow(m)); thr <- numeric(nrow(m)); fold_auc <- numeric(5)
  for (f in 1:5) { te <- m[[scheme]] == f
    set.seed(42)
    inner <- if (scheme == "g_state") m$g_state[!te] else NULL        # inner CV also on unseen states
    r <- tune_and_test(mo, m[!te, ], m[te, ], "random", variants[[va]], folds = inner)
    p[te] <- r$p; thr[te] <- r$thr; fold_auc[f] <- auc(m$y[te], r$p) }
  yh <- p >= thr                                              # each fold's own tuned threshold
  tp <- sum(yh & m$y == 1)
  res[[length(res) + 1]] <- data.frame(scheme = sub("g_", "", scheme), variant = va, model = mo,
    fold_mean = round(mean(fold_auc), 3), fold_min = round(min(fold_auc), 3), fold_max = round(max(fold_auc), 3),
    pooled = round(auc(m$y, p), 3),
    prec = round(tp / sum(yh), 3), rec = round(tp / sum(m$y == 1), 3), row.names = NULL)
  cat(".")
}
res <- do.call(rbind, res)
cat("\n\n=== ROC-AUC: mean over the 5 test folds with range, pooled out-of-fold value, precision and recall ===\n")
print(res, row.names = FALSE)
w <- reshape(res[, c("scheme", "variant", "model", "fold_mean")], idvar = c("variant", "model"),
             timevar = "scheme", direction = "wide")
w$diff <- w$fold_mean.state - w$fold_mean.random
cat("\n=== Unseen states minus ordinary CV ===\n"); print(w, row.names = FALSE)
write.csv(res, file.path(out_dir, "results_state_split.csv"), row.names = FALSE)
cat("\nstates per group:\n"); for (g in 1:5) cat(g, ":", paste(sort(names(grp_of)[grp_of == g]), collapse = ", "), "\n")
