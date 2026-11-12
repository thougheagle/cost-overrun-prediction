# 05_models.R
# Checkpoint II: six classifiers, two splits, threshold tuning, ablation, near-complete cross-check.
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

# ======================= metrics =======================
auc <- function(y, p) { r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
f1  <- function(y, p, thr) { yh <- p >= thr; tp <- sum(yh & y == 1)
  if (tp == 0) return(0); pr <- tp / sum(yh); rc <- tp / sum(y == 1); 2 * pr * rc / (pr + rc) }
best_thr <- function(y, p) {                    # threshold that maximizes F1 on validation data
  cand <- sort(unique(p)); cand[which.max(sapply(cand, function(th) f1(y, p, th)))] }
scores <- function(y, p, thr) {
  yh <- as.integer(p >= thr); tp <- sum(yh == 1 & y == 1)
  prec <- if (sum(yh) > 0) tp / sum(yh) else NA; rec <- tp / sum(y == 1)
  c(acc = mean(yh == y), prec = prec, rec = rec, f1 = f1(y, p, thr),
    roc_auc = auc(y, p), thr = thr)
}

# ======================= preprocessing (fitted on training rows only) =======================
# sector overrun rate: computed like cross-validation, so a project's own label never enters its value.
# Training rows: overrun share of their (pooled) sector in the other 4 of 5 folds.
# Evaluation rows: overrun share of their sector in the whole training set.
sector_rate <- function(s_tr, y_tr, s_ev, k = 5) {
  g <- mean(y_tr)
  enc <- function(s_fit, y_fit, s_new) {
    r <- tapply(y_fit, s_fit, mean); out <- r[as.character(s_new)]
    out[is.na(out)] <- g; as.numeric(out)               # sector absent from the fold: overall share
  }
  fold <- sample(rep(1:k, length.out = length(y_tr)))
  r_tr <- numeric(length(y_tr))
  for (f in 1:k) r_tr[fold == f] <- enc(s_tr[fold != f], y_tr[fold != f], s_tr[fold == f])
  list(tr = r_tr, ev = enc(s_tr, y_tr, s_ev))
}

prep <- function(tr, ev, drop = character(0)) {
  med <- median(tr$planned_duration, na.rm = TRUE)
  mk <- function(x) {
    dur <- ifelse(is.na(x$planned_duration), med, x$planned_duration)
    data.frame(log_cost = log(x$cost_original), log_dur = log(dur),
               dur_missing = as.integer(is.na(x$planned_duration)),
               log_cpm = log(x$cost_original / dur), approval_year = x$approval_year)
  }
  Ftr <- mk(tr); Fev <- mk(ev)
  for (v in c("sector", "state")) {                         # rare categories (< 10 training rows) -> "other"
    keep <- names(which(table(tr[[v]]) >= 10)); lv <- c(keep, "other")
    Ftr[[paste0(v, "_g")]] <- factor(ifelse(tr[[v]] %in% keep, tr[[v]], "other"), levels = lv)
    Fev[[paste0(v, "_g")]] <- factor(ifelse(ev[[v]] %in% keep, ev[[v]], "other"), levels = lv)
  }
  sr <- sector_rate(Ftr$sector_g, tr$y, Fev$sector_g)
  Ftr$sector_rate <- sr$tr; Fev$sector_rate <- sr$ev
  Ftr <- Ftr[, setdiff(names(Ftr), drop)]; Fev <- Fev[, setdiff(names(Fev), drop)]
  num <- names(Ftr)[sapply(Ftr, is.numeric)]                 # standardization for KNN and LDA
  mu <- sapply(Ftr[num], mean); s <- sapply(Ftr[num], sd); s[s == 0] <- 1
  X <- function(F) cbind(scale(as.matrix(F[num]), mu, s),
                         model.matrix(~ sector_g + state_g, F)[, -1, drop = FALSE])
  list(Ftr = Ftr, Fev = Fev, Xtr = X(Ftr), Xev = X(Fev))
}

# ======================= the six classifiers =======================
fit_predict <- function(model, P, ytr, hp) {
  yf <- factor(ytr, levels = c(0, 1))
  switch(model,
    logistic = {                       # log_cpm = log_cost - log_dur is redundant in a linear model
      D <- P$Ftr; D$log_cpm <- NULL; D$y <- ytr
      fit <- suppressWarnings(glm(y ~ ., data = D, family = binomial))
      suppressWarnings(predict(fit, P$Fev, type = "response")) },
    lda = {                            # columns without variation inside a class are left out
      keep <- apply(P$Xtr, 2, function(x) all(tapply(x, yf, var) > 0))
      fit <- suppressWarnings(lda(P$Xtr[, keep, drop = FALSE], yf))
      predict(fit, P$Xev[, keep, drop = FALSE])$posterior[, "1"] },
    knn = {
      r <- knn(P$Xtr, P$Xev, yf, k = hp$k, prob = TRUE); pr <- attr(r, "prob")
      ifelse(r == "1", pr, 1 - pr) },
    nb = {
      fit <- naiveBayes(P$Ftr, yf, laplace = 1)
      predict(fit, P$Fev, type = "raw")[, "1"] },
    tree = {
      D <- P$Ftr; D$y <- yf
      fit <- rpart(y ~ ., data = D, method = "class",
                   control = rpart.control(cp = hp$cp, minbucket = 10, xval = 0))
      predict(fit, P$Fev, type = "prob")[, "1"] },
    rf = {
      fit <- randomForest(P$Ftr, yf, ntree = 500, mtry = hp$mtry)
      predict(fit, P$Fev, type = "prob")[, "1"] })
}
models <- c("logistic", "lda", "knn", "nb", "tree", "rf")
grid <- list(
  logistic = list(list()), lda = list(list()), nb = list(list()),
  knn  = lapply(c(5, 15, 25, 45), function(k) list(k = k)),
  tree = lapply(c(0.002, 0.005, 0.01, 0.02, 0.05), function(cp) list(cp = cp)),
  rf   = lapply(c(2, 3, 5), function(mt) list(mtry = mt)))
hp_str <- function(hp) if (length(hp) == 0) "-" else paste(names(hp), unlist(hp), sep = "=", collapse = ",")

# ======================= tuning + final fit =======================
# tuning data: random split -> 5-fold stratified CV inside training;
#              time split   -> train on approvals before 2021, validate on 2021 onward (still inside training)
tune_and_test <- function(model, tr, te, mode, drop = character(0)) {
  if (mode == "random") {
    folds <- integer(nrow(tr))
    for (cl in 0:1) { i <- which(tr$y == cl); folds[i] <- sample(rep(1:5, length.out = length(i))) }
    val_pred <- function(hp) { p <- numeric(nrow(tr))
      for (f in 1:5) { P <- prep(tr[folds != f, ], tr[folds == f, ], drop)
        p[folds == f] <- fit_predict(model, P, tr$y[folds != f], hp) }
      list(y = tr$y, p = p) }
  } else {
    v <- tr$t >= 2021
    val_pred <- function(hp) { P <- prep(tr[!v, ], tr[v, ], drop)
      list(y = tr$y[v], p = fit_predict(model, P, tr$y[!v], hp)) }
  }
  vals <- lapply(grid[[model]], val_pred)
  best <- which.max(sapply(vals, function(z) auc(z$y, z$p)))
  thr  <- best_thr(vals[[best]]$y, vals[[best]]$p)
  P <- prep(tr, te, drop)
  p <- fit_predict(model, P, tr$y, grid[[model]][[best]])
  s_fp <- NULL
  if (mode == "time") {                  # same threshold, applied to the model it was tuned on (pre-2021 fit)
    Pf <- prep(tr[!v, ], te, drop)
    s_fp <- scores(te$y, fit_predict(model, Pf, tr$y[!v], grid[[model]][[best]]), thr)
  }
  list(p = p, thr = thr, hp = hp_str(grid[[model]][[best]]),
       s = scores(te$y, p, thr), s05 = scores(te$y, p, 0.5), s_fp = s_fp)
}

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
default_hp <- list(logistic = list(), lda = list(), nb = list(), knn = list(k = 15),
                   tree = list(cp = 0.01), rf = list(mtry = 3))
R <- 20; ncres <- list()
for (va in c("full", "no_year")) for (mo in models) {
  set.seed(42); st <- matrix(NA, R, 4)
  for (rep in 1:R) {
    folds <- integer(nrow(nc))
    for (cl in 0:1) { i <- which(nc$y == cl); folds[i] <- sample(rep(1:5, length.out = length(i))) }
    p <- numeric(nrow(nc))
    for (f in 1:5) { P <- prep(nc[folds != f, ], nc[folds == f, ], variants[[va]])
      p[folds == f] <- fit_predict(mo, P, nc$y[folds != f], default_hp[[mo]]) }
    yh <- p >= 0.5
    st[rep, ] <- c(auc(nc$y, p), f1(nc$y, p, 0.5), mean(yh == nc$y),
                   (mean(yh[nc$y == 1]) + mean(!yh[nc$y == 0])) / 2)        # balanced accuracy
  }
  ncres[[length(ncres) + 1]] <- data.frame(variant = va, model = mo,
    roc = round(mean(st[, 1]), 3), roc_lo = round(quantile(st[, 1], 0.025), 3), roc_hi = round(quantile(st[, 1], 0.975), 3),
    f1_05 = round(mean(st[, 2]), 3), acc_05 = round(mean(st[, 3]), 3), bal_acc_05 = round(mean(st[, 4]), 3), row.names = NULL)
}
ncres <- do.call(rbind, ncres)
cat("(20 x repeated stratified 5-fold CV, default hyperparameters; interval = 2.5-97.5% of the 20 repeats)\n")
cat("majority baseline (always 'overrun'): accuracy =", round(mean(nc$y), 3), "| F1 =",
    round(2 * mean(nc$y) / (1 + mean(nc$y)), 3), "| balanced accuracy = 0.5\n")
cat("(sector_overrun_rate on this subset is built from label_spent, inside each fold)\n")
print(ncres, row.names = FALSE)
write.csv(ncres, file.path(out_dir, "results_near_complete.csv"), row.names = FALSE)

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
