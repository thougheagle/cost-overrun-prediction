# 07_three_class.R
# Checkpoint II: first run of the three-class extension (no / small / large overrun), random split only.
#   Input : pipeline/projects_clean.csv
#   Output: printed tables, pipeline/results_three_class.csv
# Packages: nnet, MASS, class, rpart ship with R; e1071 (naive Bayes) and randomForest from CRAN.
# Decision rule: chosen by 5-fold CV inside the training set (never on the test set) between
#   (a) plain: the most probable class, and
#   (b) equal priors: the class with the highest probability divided by its training share
#       (Bayes classifier with equal prior probabilities, ISLR Ch. 4).
# The chosen rule is then applied once to the test set.
# Usage: Rscript pipeline/07_three_class.R [clean.csv] [output folder]

suppressPackageStartupMessages({
  library(nnet); library(MASS); library(class); library(rpart); library(e1071); library(randomForest)
})
args <- commandArgs(trailingOnly = TRUE)
clean_path <- if (length(args) >= 1) args[1] else "pipeline/projects_clean.csv"
out_dir    <- if (length(args) >= 2) args[2] else "pipeline"

d <- read.csv(clean_path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
m <- d[!is.na(d$label_anticipated) & !is.na(d$approval_year), ]
m$y <- as.integer(m$label_anticipated)

# same preprocessing as 05_models.R (sector rate uses the binary overrun label)
sector_rate <- function(s_tr, y_tr, s_ev, k = 5) {
  g <- mean(y_tr)
  enc <- function(s_fit, y_fit, s_new) {
    r <- tapply(y_fit, s_fit, mean); out <- r[as.character(s_new)]
    out[is.na(out)] <- g; as.numeric(out)
  }
  fold <- sample(rep(1:k, length.out = length(y_tr)))
  r_tr <- numeric(length(y_tr))
  for (f in 1:k) r_tr[fold == f] <- enc(s_tr[fold != f], y_tr[fold != f], s_tr[fold == f])
  list(tr = r_tr, ev = enc(s_tr, y_tr, s_ev))
}
prep <- function(tr, ev) {
  med <- median(tr$planned_duration, na.rm = TRUE)
  mk <- function(x) {
    dur <- ifelse(is.na(x$planned_duration), med, x$planned_duration)
    data.frame(log_cost = log(x$cost_original), log_dur = log(dur),
               dur_missing = as.integer(is.na(x$planned_duration)),
               log_cpm = log(x$cost_original / dur), approval_year = x$approval_year)
  }
  Ftr <- mk(tr); Fev <- mk(ev)
  for (v in c("sector", "state")) {
    keep <- names(which(table(tr[[v]]) >= 10)); lv <- c(keep, "other")
    Ftr[[paste0(v, "_g")]] <- factor(ifelse(tr[[v]] %in% keep, tr[[v]], "other"), levels = lv)
    Fev[[paste0(v, "_g")]] <- factor(ifelse(ev[[v]] %in% keep, ev[[v]], "other"), levels = lv)
  }
  sr <- sector_rate(Ftr$sector_g, tr$y, Fev$sector_g); Ftr$sector_rate <- sr$tr; Fev$sector_rate <- sr$ev
  num <- names(Ftr)[sapply(Ftr, is.numeric)]
  mu <- sapply(Ftr[num], mean); s <- sapply(Ftr[num], sd); s[s == 0] <- 1
  X <- function(F) cbind(scale(as.matrix(F[num]), mu, s), model.matrix(~ sector_g + state_g, F)[, -1, drop = FALSE])
  list(Ftr = Ftr, Fev = Fev, Xtr = X(Ftr), Xev = X(Fev))
}

# same random test set as 04 and 05
set.seed(42)
idx1 <- which(m$y == 1); idx0 <- which(m$y == 0)
te_i <- c(sample(idx1, round(0.2 * length(idx1))), sample(idx0, round(0.2 * length(idx0))))
tr <- m[-te_i, ]; te <- m[te_i, ]

# cut-off between small and large: median overrun % among training overruns, fixed before any model is fit
cut <- median(tr$overrun_pct[tr$y == 1])
lab3 <- function(x) factor(ifelse(x$y == 0, "none", ifelse(x$overrun_pct <= cut, "small", "large")),
                           levels = c("none", "small", "large"))
tr$y3 <- lab3(tr); te$y3 <- lab3(te)
cat(sprintf("cut-off (training median of overrun %%): %.1f%%\n", cut))
cat("training classes:"); print(table(tr$y3)); cat("test classes:"); print(table(te$y3))

# hyperparameters: those selected for the binary task on the random split (05_models.R)
lv <- levels(tr$y3)
knn_prob <- function(Xtr, Xev, cl, k) {                       # share of each class among the k nearest
  t(apply(Xev, 1, function(x) { dist <- sqrt(colSums((t(Xtr) - x)^2))
    nn <- order(dist)[1:k]; setNames(as.numeric(table(factor(cl[nn], levels = lv))) / k, lv) }))
}
class_prob <- function(mo, P, y3) {                             # class probabilities of one model
  pm <- switch(mo,
    logistic = { D <- P$Ftr; D$log_cpm <- NULL; D$y3 <- y3
                 predict(multinom(y3 ~ ., data = D, trace = FALSE, maxit = 500), P$Fev, type = "probs") },
    lda      = { keep <- apply(P$Xtr, 2, function(x) all(tapply(x, y3, var) > 0))
                 predict(suppressWarnings(lda(P$Xtr[, keep], y3)), P$Xev[, keep])$posterior },
    knn      = knn_prob(P$Xtr, P$Xev, y3, k = 15),
    nb       = predict(naiveBayes(P$Ftr, y3, laplace = 1), P$Fev, type = "raw"),
    tree     = { D <- P$Ftr; D$y3 <- y3
                 predict(rpart(y3 ~ ., data = D, method = "class",
                               control = rpart.control(cp = 0.005, minbucket = 10, xval = 0)), P$Fev, type = "prob") },
    rf       = predict(randomForest(P$Ftr, y3, ntree = 500, mtry = 3), P$Fev, type = "prob"))
  as.matrix(pm)[, lv, drop = FALSE]
}
decide <- function(pm, prior = NULL) {
  if (!is.null(prior)) pm <- sweep(pm, 2, prior, "/")
  factor(lv[apply(pm, 1, which.max)], levels = lv)
}
per_class <- function(y, p) sapply(levels(y), function(k) {
  tp <- sum(p == k & y == k); pr <- if (sum(p == k) > 0) tp / sum(p == k) else NA; rc <- tp / sum(y == k)
  f <- if (is.na(pr) || pr + rc == 0) 0 else 2 * pr * rc / (pr + rc); c(prec = pr, rec = rc, f1 = f) })
macro_f1 <- function(y, p) mean(per_class(y, p)["f1", ])
models <- c("logistic", "lda", "knn", "nb", "tree", "rf")

# ---- step 1: choose the decision rule with 5-fold CV inside the training set ----
set.seed(42)
folds <- integer(nrow(tr))
for (k in lv) { i <- which(tr$y3 == k); folds[i] <- sample(rep(1:5, length.out = length(i))) }
cvres <- do.call(rbind, lapply(models, function(mo) {
  oof <- matrix(NA, nrow(tr), 3, dimnames = list(NULL, lv))
  for (f in 1:5) { Pf <- prep(tr[folds != f, ], tr[folds == f, ])
    oof[folds == f, ] <- class_prob(mo, Pf, tr$y3[folds != f]) }
  prior_f <- as.numeric(table(tr$y3)) / nrow(tr)
  pl <- decide(oof); eq <- decide(oof, prior_f)
  data.frame(model = mo, plain_macro_f1 = round(macro_f1(tr$y3, pl), 3),
             plain_rec_small = round(mean(pl[tr$y3 == "small"] == "small"), 3),
             equal_macro_f1 = round(macro_f1(tr$y3, eq), 3),
             equal_rec_small = round(mean(eq[tr$y3 == "small"] == "small"), 3), row.names = NULL) }))
cat("\n=== Step 1: decision rule, 5-fold CV inside the training set ===\n"); print(cvres, row.names = FALSE)
use_equal <- mean(cvres$equal_macro_f1) > mean(cvres$plain_macro_f1)
cat("chosen rule:", if (use_equal) "equal priors" else "plain most probable class", "\n")
write.csv(cvres, file.path(out_dir, "results_three_class_cv.csv"), row.names = FALSE)

# ---- step 2: fit on the full training set, predict the test set once ----
P <- prep(tr, te); prior <- as.numeric(table(tr$y3)) / nrow(tr)
set.seed(42)
pred <- lapply(setNames(models, models), function(mo) decide(class_prob(mo, P, tr$y3), if (use_equal) prior))
pred$majority <- factor(rep("none", nrow(te)), levels = levels(te$y3))

res <- do.call(rbind, lapply(names(pred), function(mo) { pc <- per_class(te$y3, pred[[mo]])
  data.frame(model = mo, acc = round(mean(pred[[mo]] == te$y3), 3),
             rec_none = round(pc["rec", "none"], 3), rec_small = round(pc["rec", "small"], 3),
             rec_large = round(pc["rec", "large"], 3), prec_large = round(pc["prec", "large"], 3),
             macro_f1 = round(mean(pc["f1", ]), 3)) }))
set.seed(42)                                                    # bootstrap interval for macro-F1
bs <- replicate(1000, sample(nrow(te), replace = TRUE))
res$mf1_lo <- res$mf1_hi <- NA
for (i in seq_len(nrow(res))) { p <- pred[[res$model[i]]]
  v <- apply(bs, 2, function(j) mean(per_class(te$y3[j], p[j])["f1", ]))
  res$mf1_lo[i] <- round(quantile(v, 0.025), 3); res$mf1_hi[i] <- round(quantile(v, 0.975), 3) }
cat("\n=== Three classes, random split test set (macro-F1 with 95% bootstrap interval) ===\n")
print(res, row.names = FALSE)
cat("\nconfusion matrix, random forest (rows = true, columns = predicted):\n")
print(table(true = te$y3, predicted = pred$rf))
write.csv(res, file.path(out_dir, "results_three_class.csv"), row.names = FALSE)
