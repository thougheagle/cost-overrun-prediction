# 05_models.R
# Six classifiers, two splits, threshold choice, ablation, cohorts, near-complete cross-check (nested CV),
# checks without the 12 overruns below 0.1% and without the 4 projects below Rs. 150 crore, and
# confusion matrices, and an error analysis of the random forest by sector and state (Tables IV-VIII, XI, XII, Fig. 4).
#   Input : pipeline/projects_clean.csv   (from 02_clean_and_label.R)
#   Output: printed tables, pipeline/results_*.csv, pipeline/fig_models.pdf
# Packages: class, MASS (LDA) and rpart ship with R; e1071 (naive Bayes) and randomForest from CRAN.
# Usage: Rscript pipeline/05_models.R [clean.csv] [output folder]

suppressPackageStartupMessages({
  library(class); library(MASS); library(rpart); library(e1071); library(randomForest)
})
args <- commandArgs(trailingOnly = TRUE)
clean_path <- if (length(args) >= 1) args[1] else "pipeline/projects_clean.csv"
out_dir    <- if (length(args) >= 2) args[2] else "pipeline"
cat("R version:", R.version.string, "\n")

d <- read.csv(clean_path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
m <- d[!is.na(d$label_anticipated) & !is.na(d$approval_year), ]
m$y <- as.integer(m$label_anticipated)
m$t <- m$approval_year + (m$approval_month - 1) / 12          # approval date as decimal year
cat("projects with label and approval date:", nrow(m), "\n")

# shared functions (run from the project folder, or from inside pipeline/)
source(if (file.exists("pipeline/00_functions.R")) "pipeline/00_functions.R" else "00_functions.R")

# ======================= splits =======================
set.seed(42)                                                  # same random test set as 04_baseline_eda.R
idx1 <- which(m$y == 1); idx0 <- which(m$y == 0)
te_r <- c(sample(idx1, round(0.2 * length(idx1))), sample(idx0, round(0.2 * length(idx0))))
o <- order(m$t, m$sl)                                         # chronological 80/20: oldest 80% train
n_tr <- round(0.8 * nrow(m))
splits <- list(random = list(tr = m[-te_r, ], te = m[te_r, ]),
               time   = list(tr = m[o[1:n_tr], ], te = m[o[(n_tr + 1):nrow(m)], ]))
for (sp in names(splits)) { s <- splits[[sp]]
  cat(sprintf("\n%s split: train %d (overrun %.1f%%, approved %s to %s) | test %d (overrun %.1f%%, %d overruns, approved %s to %s)\n",
    sp, nrow(s$tr), 100 * mean(s$tr$y), min(s$tr$approval_year), max(s$tr$approval_year),
    nrow(s$te), 100 * mean(s$te$y), sum(s$te$y), min(s$te$approval_year), max(s$te$approval_year)))
  if (sp == "time") cat(sprintf("  validation block inside training (approved 2021 onward): %d projects, %d overruns\n",
    sum(s$tr$t >= 2021), sum(s$tr$y[s$tr$t >= 2021])))
  if (sp == "time") cat(sprintf("  first test project approved %d/%d\n",
    s$te$approval_month[1], s$te$approval_year[1]))
}

# ======================= main comparison + ablation =======================
variants <- list(full = character(0), no_year = "approval_year",
                 no_sector_rate = "sector_rate", no_both = c("approval_year", "sector_rate"))
res <- list(); preds <- list()
for (sp in names(splits)) for (va in names(variants)) for (mo in models) {
  set.seed(42)
  r <- tune_and_test(mo, splits[[sp]]$tr, splits[[sp]]$te, sp, variants[[va]])
  res[[length(res) + 1]] <- data.frame(split = sp, variant = va, model = mo, hp = r$hp,
                                       t(round(r$s, 3)), prec05 = round(r$s05["prec"], 3),
                                       rec05 = round(r$s05["rec"], 3), row.names = NULL)
  preds[[paste(sp, va, mo)]] <- r
  cat(".")
}
res <- do.call(rbind, res)
base <- do.call(rbind, lapply(names(splits), function(sp) { y <- splits[[sp]]$te$y
  data.frame(split = sp, acc = round(mean(y == 0), 3), overrun_share = round(mean(y), 3)) }))
cat("\n\n=== Majority baseline (always 'no overrun'): ROC-AUC 0.5, precision undefined, recall 0 ===\n")
print(base, row.names = FALSE)
cat("\n=== Main comparison (all features), threshold tuned on validation data ===\n")
print(res[res$variant == "full", c("split", "model", "hp", "acc", "prec", "rec", "f1", "roc_auc", "thr")], row.names = FALSE)
cat("\n=== Calibration: precision / recall at default threshold 0.5 vs. tuned threshold ===\n")
print(res[res$variant == "full", c("split", "model", "prec05", "rec05", "prec", "rec")], row.names = FALSE)
cat("\n=== Threshold transfer (time split): refit on all training data vs. pre-2021 model the threshold was tuned on ===\n")
tt <- do.call(rbind, lapply(models, function(mo) { r <- preds[[paste("time", "full", mo)]]
  data.frame(model = mo, thr = round(r$thr, 3),
             refit_prec = round(r$s["prec"], 3), refit_rec = round(r$s["rec"], 3), refit_auc = round(r$s["roc_auc"], 3),
             pre2021_prec = round(r$s_fp["prec"], 3), pre2021_rec = round(r$s_fp["rec"], 3),
             pre2021_auc = round(r$s_fp["roc_auc"], 3), row.names = NULL) }))
print(tt, row.names = FALSE); write.csv(tt, file.path(out_dir, "results_threshold_transfer.csv"), row.names = FALSE)

# ---- why does ROC-AUC drop on the time split? score the random-split models on their recent test projects ----
te <- splits$random$te; rec <- te$t >= 2022 + 2 / 12                 # approved from March 2022
cat(sprintf("\n=== Random-split models on random-split test projects approved from 3/2022: %d projects, %d overruns ===\n",
            sum(rec), sum(te$y[rec])))
gap <- do.call(rbind, lapply(models, function(mo) {
  data.frame(model = mo, random_all = round(auc(te$y, preds[[paste("random", "full", mo)]]$p), 3),
             random_recent = round(auc(te$y[rec], preds[[paste("random", "full", mo)]]$p[rec]), 3),
             time_split = round(auc(splits$time$te$y, preds[[paste("time", "full", mo)]]$p), 3), row.names = NULL) }))
print(gap, row.names = FALSE); write.csv(gap, file.path(out_dir, "results_gap.csv"), row.names = FALSE)

cat("\n=== Ablation: ROC-AUC on the test set ===\n")
ab <- reshape(res[, c("split", "model", "variant", "roc_auc")], idvar = c("split", "model"),
              timevar = "variant", direction = "wide")
names(ab) <- sub("roc_auc.", "", names(ab)); print(ab, row.names = FALSE)
write.csv(res, file.path(out_dir, "results_main.csv"), row.names = FALSE)

# ======================= bootstrap 95% intervals on the test sets (full models) =======================
set.seed(42)
B <- 1000; ci <- list()
for (sp in names(splits)) { y <- splits[[sp]]$te$y
  bs <- replicate(B, sample(length(y), replace = TRUE))
  for (mo in models) { r <- preds[[paste(sp, "full", mo)]]
    st <- apply(bs, 2, function(i) c(auc(y[i], r$p[i]), f1(y[i], r$p[i], r$thr)))
    q <- apply(st, 1, quantile, c(0.025, 0.975), na.rm = TRUE)
    ci[[length(ci) + 1]] <- data.frame(split = sp, model = mo,
      roc = round(auc(y, r$p), 3), roc_lo = round(q[1, 1], 3), roc_hi = round(q[2, 1], 3),
      f1_lo = round(q[1, 2], 3), f1_hi = round(q[2, 2], 3))
  } }
ci <- do.call(rbind, ci)
cat("\n=== Paired bootstrap: ROC-AUC difference random forest minus other model (same 1,000 resamples) ===\n")
set.seed(42); pd <- list()
for (sp in names(splits)) { y <- splits[[sp]]$te$y
  bs <- replicate(B, sample(length(y), replace = TRUE))
  p_rf <- preds[[paste(sp, "full", "rf")]]$p
  for (mo in c("lda", "knn", "logistic")) { p_o <- preds[[paste(sp, "full", mo)]]$p
    dif <- apply(bs, 2, function(i) auc(y[i], p_rf[i]) - auc(y[i], p_o[i]))
    pd[[length(pd) + 1]] <- data.frame(split = sp, comparison = paste("rf -", mo),
      diff = round(auc(y, p_rf) - auc(y, p_o), 3), lo = round(quantile(dif, 0.025), 3),
      hi = round(quantile(dif, 0.975), 3), share_above_0 = round(mean(dif > 0), 3), row.names = NULL) } }
pd <- do.call(rbind, pd); print(pd, row.names = FALSE)
write.csv(pd, file.path(out_dir, "results_paired_diff.csv"), row.names = FALSE)
cat("\n=== Bootstrap 95% intervals (1,000 resamples of the test set) ===\n"); print(ci, row.names = FALSE)
write.csv(ci, file.path(out_dir, "results_ci.csv"), row.names = FALSE)

# ======================= within-cohort evaluation (random split test set) =======================
# if a model only learned project age, its ROC-AUC inside an approval-year cohort would drop to about 0.5
te <- splits$random$te
coh <- cut(te$approval_year, c(-Inf, 2016, 2019, Inf), labels = c("<=2016", "2017-2019", "2020-2024"))
cat("\n=== Within-cohort ROC-AUC, random split test set ===\n")
print(data.frame(cohort = levels(coh), n = as.vector(table(coh)), overruns = as.vector(tapply(te$y, coh, sum)),
                 share = round(as.vector(tapply(te$y, coh, mean)), 3)), row.names = FALSE)
cw <- list()
for (va in c("full", "no_year")) for (mo in models) { p <- preds[[paste("random", va, mo)]]$p
  a <- sapply(levels(coh), function(k) auc(te$y[coh == k], p[coh == k]))
  cw[[length(cw) + 1]] <- data.frame(variant = va, model = mo, t(round(a, 3)), check.names = FALSE) }
cw <- do.call(rbind, cw); print(cw, row.names = FALSE)
write.csv(cw, file.path(out_dir, "results_cohorts.csv"), row.names = FALSE)

# ======================= what drives the time-split models? =======================
s <- splits$time; P <- prep(s$tr, s$te)
D <- P$Ftr; D$log_cpm <- NULL; D$y <- s$tr$y
lr <- suppressWarnings(glm(y ~ ., data = D, family = binomial))
cat("\n=== Logistic (time split, training data, unweighted): approval_year ===\n")
print(round(summary(lr)$coefficients["approval_year", ], 4))
cat("odds ratio per later approval year:", round(exp(coef(lr)["approval_year"]), 3), "\n")
set.seed(42)
yf <- factor(s$tr$y)
best_mtry <- as.numeric(sub("mtry=", "", res$hp[res$split == "time" & res$variant == "full" & res$model == "rf"]))
rfi <- randomForest(P$Ftr, yf, ntree = 500, mtry = best_mtry, importance = TRUE)
imp <- data.frame(gini = importance(rfi, type = 2)[, 1],         # mean decrease in Gini index (ISLR Ch. 8)
                  permutation = importance(rfi, type = 1)[, 1])  # mean decrease in accuracy when the variable is shuffled
imp$rank_gini <- rank(-imp$gini); imp$rank_perm <- rank(-imp$permutation)
cat("\n=== Random forest variable importance (time split): Gini and permutation ===\n")
print(round(imp[order(-imp$permutation), ], 2))

# ======================= near-complete cross-check (label = money spent) =======================
nc <- d[d$near_complete %in% TRUE & !is.na(d$label_spent) & !is.na(d$approval_year), ]
nc$y <- as.integer(nc$label_spent)
cat(sprintf("\n=== Near-complete subset: n = %d, overrun by spending %.1f%% ===\n", nrow(nc), 100 * mean(nc$y)))
# hyperparameters are tuned inside the subset (nested CV): within each outer training part,
# a 5-fold inner CV picks k, cp or mtry by ROC-AUC; the outer held-out fold is never used for tuning.
tune_inner <- function(mo, dat, drop) {
  if (length(grid[[mo]]) == 1) return(grid[[mo]][[1]])
  fi <- integer(nrow(dat))
  for (cl in 0:1) { i <- which(dat$y == cl); fi[i] <- sample(rep(1:5, length.out = length(i))) }
  a <- sapply(grid[[mo]], function(hp) { p <- numeric(nrow(dat))
    for (f in 1:5) { P <- prep(dat[fi != f, ], dat[fi == f, ], drop)
      p[fi == f] <- fit_predict(mo, P, dat$y[fi != f], hp) }
    auc(dat$y, p) })
  grid[[mo]][[which.max(a)]]
}
R <- 20; ncres <- list(); chosen <- list()
for (va in c("full", "no_year")) for (mo in models) {
  set.seed(42); st <- matrix(NA, R, 4)
  for (rep in 1:R) {
    folds <- integer(nrow(nc))
    for (cl in 0:1) { i <- which(nc$y == cl); folds[i] <- sample(rep(1:5, length.out = length(i))) }
    p <- numeric(nrow(nc))
    for (f in 1:5) { inner <- nc[folds != f, ]
      hp <- tune_inner(mo, inner, variants[[va]])
      chosen[[length(chosen) + 1]] <- data.frame(variant = va, model = mo, hp = hp_str(hp))
      P <- prep(inner, nc[folds == f, ], variants[[va]])
      p[folds == f] <- fit_predict(mo, P, nc$y[folds != f], hp) }
    yh <- p >= 0.5
    st[rep, ] <- c(auc(nc$y, p), f1(nc$y, p, 0.5), mean(yh == nc$y),
                   (mean(yh[nc$y == 1]) + mean(!yh[nc$y == 0])) / 2)        # balanced accuracy
  }
  ncres[[length(ncres) + 1]] <- data.frame(variant = va, model = mo,
    roc = round(mean(st[, 1]), 3), roc_lo = round(quantile(st[, 1], 0.025), 3), roc_hi = round(quantile(st[, 1], 0.975), 3),
    f1_05 = round(mean(st[, 2]), 3), acc_05 = round(mean(st[, 3]), 3), bal_acc_05 = round(mean(st[, 4]), 3), row.names = NULL)
}
ncres <- do.call(rbind, ncres)
cat("(20 x repeated stratified 5-fold CV, hyperparameters tuned by inner 5-fold CV; interval = 2.5-97.5% of the 20 repeats)\n")
cat("majority baseline (always 'overrun'): accuracy =", round(mean(nc$y), 3), "| F1 =",
    round(2 * mean(nc$y) / (1 + mean(nc$y)), 3), "| balanced accuracy = 0.5\n")
cat("(sector_overrun_rate on this subset is built from label_spent, inside each fold)\n")
print(ncres, row.names = FALSE)
write.csv(ncres, file.path(out_dir, "results_near_complete.csv"), row.names = FALSE)
chosen <- do.call(rbind, chosen)
cat("\nhyperparameters chosen by the inner CV (count over 20 x 5 outer folds, all features):\n")
print(table(chosen$hp[chosen$variant == "full"], chosen$model[chosen$variant == "full"])[, c("knn", "tree", "rf")])

# ======================= figure: ROC-AUC with 95% intervals =======================
pdf(file.path(out_dir, "fig_models.pdf"), width = 3.5, height = 2.4, pointsize = 8)
par(mar = c(3.2, 6.2, 0.6, 0.6), mgp = c(2.1, 0.6, 0))
lab <- c(logistic = "Logistic", lda = "LDA", knn = "KNN", nb = "Naive Bayes", tree = "Tree", rf = "Random forest")
yy <- rev(seq_along(models))
plot(NA, xlim = c(0.3, 0.9), ylim = c(0.5, length(models) + 0.5), yaxt = "n",
     xlab = "ROC-AUC on test set (95% bootstrap interval)", ylab = "")
axis(2, at = yy, labels = lab[models], las = 1); abline(v = 0.5, lty = 3, col = "grey50")
for (sp in c("random", "time")) { z <- ci[ci$split == sp, ]; off <- if (sp == "random") 0.15 else -0.15
  segments(z$roc_lo, yy + off, z$roc_hi, yy + off, col = if (sp == "random") "grey55" else "black")
  points(z$roc, yy + off, pch = if (sp == "random") 1 else 16) }
legend("topleft", c("Random split", "Time split"), pch = c(1, 16), col = c("grey55", "black"),
       lty = 1, bty = "n", cex = 0.9)
dev.off()
cat("\nsaved results_main.csv, results_ci.csv, results_near_complete.csv, fig_models.pdf\n")

# ======================= sensitivity: 12 overruns below 0.1% counted as "no overrun" =======================
tiny <- !is.na(m$overrun_pct) & m$y == 1 & m$overrun_pct < 0.1
cat(sprintf("\n=== Sensitivity: %d overruns below 0.1%% of the original cost relabeled as 'no overrun' ===\n", sum(tiny)))
for (sp in names(splits)) cat(sprintf("  %s split: %d of them in the test set (of %d test overruns)\n", sp,
  sum(tiny[match(rownames(splits[[sp]]$te), rownames(m))]), sum(splits[[sp]]$te$y)))
sens <- list()
for (sp in names(splits)) {
  m2 <- m; m2$y[tiny] <- 0                                     # same rows as the main splits
  tr2 <- m2[rownames(splits[[sp]]$tr), ]; te2 <- m2[rownames(splits[[sp]]$te), ]
  for (mo in models) { set.seed(42); r <- tune_and_test(mo, tr2, te2, sp)
    sens[[length(sens) + 1]] <- data.frame(split = sp, model = mo,
      roc_original = res$roc_auc[res$split == sp & res$variant == "full" & res$model == mo],
      roc_relabelled = round(r$s["roc_auc"], 3), row.names = NULL) } }
sens <- do.call(rbind, sens); print(sens, row.names = FALSE)
write.csv(sens, file.path(out_dir, "results_tiny_overruns.csv"), row.names = FALSE)


# ======================= sensitivity: projects that entered the report only through a revision =======================
# the report lists projects whose current estimate is at least Rs. 150 crore; projects with an original cost
# below 150 are included only because their cost was revised upward, so their label is fixed by inclusion
low <- m$cost_original < 150
cat(sprintf("\n=== Sensitivity: %d projects with original cost below Rs. 150 crore removed (overrun share %.2f) ===\n",
            sum(low), mean(m$y[low])))
sens2 <- list()
for (sp in names(splits)) {
  tr3 <- splits[[sp]]$tr[splits[[sp]]$tr$cost_original >= 150, ]
  te3 <- splits[[sp]]$te[splits[[sp]]$te$cost_original >= 150, ]
  for (mo in models) { set.seed(42); r <- tune_and_test(mo, tr3, te3, sp)
    sens2[[length(sens2) + 1]] <- data.frame(split = sp, model = mo, n_removed_test = nrow(splits[[sp]]$te) - nrow(te3),
      roc_original = res$roc_auc[res$split == sp & res$variant == "full" & res$model == mo],
      roc_without_low = round(r$s["roc_auc"], 3), row.names = NULL) } }
sens2 <- do.call(rbind, sens2); print(sens2, row.names = FALSE)
write.csv(sens2, file.path(out_dir, "results_below_150.csv"), row.names = FALSE)

# ======================= confusion matrices: random forest, tuned threshold =======================
cat("\n=== Confusion matrices, random forest at the tuned threshold (rows = true, columns = predicted) ===\n")
cm <- list()
for (sp in names(splits)) { r <- preds[[paste(sp, "full", "rf")]]; y <- splits[[sp]]$te$y; yh <- as.integer(r$p >= r$thr)
  tab <- table(true = factor(y, 0:1, c("no overrun", "overrun")), predicted = factor(yh, 0:1, c("no overrun", "overrun")))
  cat("\n", sp, "split, threshold", round(r$thr, 3), "\n"); print(tab)
  cm[[sp]] <- data.frame(split = sp, thr = round(r$thr, 3), tn = tab[1, 1], fp = tab[1, 2], fn = tab[2, 1], tp = tab[2, 2],
                         false_alarms_per_hit = round(tab[1, 2] / tab[2, 2], 2)) }
cm <- do.call(rbind, cm); print(cm, row.names = FALSE)
write.csv(cm, file.path(out_dir, "results_confusion_rf.csv"), row.names = FALSE)

# all six models: confusion matrices at the tuned threshold (both splits)
cm6 <- do.call(rbind, lapply(names(splits), function(sp) do.call(rbind, lapply(models, function(mo) {
  r <- preds[[paste(sp, "full", mo)]]; y <- splits[[sp]]$te$y; yh <- r$p >= r$thr
  data.frame(split = sp, model = mo, thr = round(r$thr, 3), tn = sum(!yh & y == 0), fp = sum(yh & y == 0),
             fn = sum(!yh & y == 1), tp = sum(yh & y == 1)) }))))
cat("\n=== Confusion matrices of all six models at the tuned threshold ===\n"); print(cm6, row.names = FALSE)
write.csv(cm6, file.path(out_dir, "results_confusion_all.csv"), row.names = FALSE)

# ======================= error analysis: where does the random forest fail? (random split test set) =======================
te <- splits$random$te; r <- preds[["random full rf"]]; yh <- r$p >= r$thr
err <- function(g) { do.call(rbind, lapply(names(which(table(g) >= 20)), function(k) { i <- g == k
  data.frame(group = k, projects = sum(i), overruns = sum(te$y[i]), share = round(mean(te$y[i]), 2),
             found = sum(yh[i] & te$y[i] == 1), recall = round(sum(yh[i] & te$y[i] == 1) / max(1, sum(te$y[i])), 2),
             false_alarms = sum(yh[i] & te$y[i] == 0), auc = if (sum(te$y[i]) > 0 && sum(te$y[i] == 0) > 0)
               round(auc(te$y[i], r$p[i]), 3) else NA) })) }
cat("\n=== Error analysis, random forest, random split test set: sectors with >= 20 test projects ===\n")
es <- err(te$sector); print(es, row.names = FALSE)
cat("\n=== Error analysis, random forest, random split test set: states with >= 20 test projects ===\n")
et <- err(te$state); print(et, row.names = FALSE)
write.csv(rbind(cbind(by = "sector", es), cbind(by = "state", et)), file.path(out_dir, "results_error_analysis.csv"), row.names = FALSE)

