# 00_functions.R
# Shared functions for 05_models.R and 08_state_split.R: metrics, preprocessing, the six classifiers,
# and the tuning protocol. Sourced, not run on its own.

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
  fac <- Filter(function(v) nlevels(Ftr[[v]]) > 1, c("sector_g", "state_g"))   # skip factors pooled into one level
  X <- function(F) { Z <- scale(as.matrix(F[num]), mu, s)
    if (length(fac) == 0) return(Z)
    cbind(Z, model.matrix(as.formula(paste("~", paste(fac, collapse = "+"))), F)[, -1, drop = FALSE]) }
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
# folds: optional fold ids for the tuning CV inside tr (e.g. state groups); default stratified 5-fold
tune_and_test <- function(model, tr, te, mode, drop = character(0), folds = NULL) {
  if (mode == "random") {
    if (is.null(folds)) {
      folds <- integer(nrow(tr))
      for (cl in 0:1) { i <- which(tr$y == cl); folds[i] <- sample(rep(1:5, length.out = length(i))) }
    }
    val_pred <- function(hp) { p <- numeric(nrow(tr))
      for (f in sort(unique(folds))) { P <- prep(tr[folds != f, ], tr[folds == f, ], drop)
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

