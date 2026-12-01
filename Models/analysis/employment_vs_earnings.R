# =============================================================================
# employment_vs_earnings.R: is "worked in the past 12 months" (binary) easier to
# predict from records than annual earnings (continuous)? DEVELOPMENT DATA ONLY.
#
# Outcome: employed = WKHP > 0 (identical to WKWN > 0). The work variables are
# the outcome here, so both tasks use the records-only (small) feature set.
# Same household-grouped 10 folds (Models/dev_folds.csv), seed 32, preprocessing
# fit inside each training fold.
#
# Classifiers: base rate, logistic regression, probability random forest
# (16-setting mtry x min_n grid, chosen by CV log loss).
# Earnings models (OLS, median RF; Part 1 settings) are also scored on how well
# their predictions rank who works.
# Run from the project root: source("Models/analysis/employment_vs_earnings.R")
# =============================================================================
suppressMessages({source(file.path("Models", "config.R")); source(file.path("Models", "R", "pipeline.R"))})
set.seed(32)
dev  <- load_dev()
fold <- load_folds(dev)
vars <- FEATURE_SETS$small
emp  <- as.integer(dev$WKHP > 0)
earn <- dev$y * Y_SCALE
th   <- max(1, parallel::detectCores() - 1)
K    <- 10

auc <- function(p, y) { r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
ll  <- function(p, y) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
clf_metrics <- function(p, y, base) {
  c(AUC = auc(p, y), Brier = mean((p - y)^2), BSS = 1 - mean((p - y)^2) / mean((base - y)^2),
    LogLoss = ll(p, y), DevExpl = 1 - ll(p, y) / ll(base, y),
    Acc = mean((p >= 0.5) == (y == 1)), AccMajority = mean(y == as.integer(mean(base) >= 0.5)))
}

# ---- out-of-fold predictions ---------------------------------------------------
oof <- data.frame(base = NA_real_, logit = NA_real_, ols_earn = NA_real_, qrf_earn = NA_real_)[rep(1, nrow(dev)), ]
grid <- expand.grid(mtry = c(2, 4, 6, 8), min_n = c(5, 20, 50, 100))
rf_oof <- matrix(NA_real_, nrow(dev), nrow(grid))

for (k in 1:K) {
  tr <- fold != k; te <- fold == k
  d_tr <- dev[tr, ]; d_te <- dev[te, ]
  oof$base[te] <- mean(emp[tr])

  # logistic regression on one-hot records (same recipe as OLS)
  d_tr$yb <- emp[tr]
  rec <- prep(make_recipe(vars, "linear", transform(d_tr, y = yb)))
  x_tr <- bake(rec, NULL); x_te <- bake(rec, transform(d_te, y = 0))
  fit <- suppressWarnings(glm(y ~ ., data = x_tr, family = binomial()))
  oof$logit[te] <- suppressWarnings(predict(fit, newdata = x_te, type = "response"))

  # probability random forest over the grid
  rec_t <- prep(make_recipe(vars, "tree", transform(d_tr, y = factor(yb, levels = 0:1))))
  xt_tr <- bake(rec_t, NULL); xt_te <- bake(rec_t, transform(d_te, y = factor(0, levels = 0:1)))
  for (g in seq_len(nrow(grid))) {
    rf <- ranger::ranger(y ~ ., data = xt_tr, probability = TRUE, num.trees = 500,
                         mtry = grid$mtry[g], min.node.size = grid$min_n[g],
                         respect.unordered.factors = "order", num.threads = th, seed = 32)
    rf_oof[te, g] <- predict(rf, xt_te, num.threads = th)$predictions[, "1"]
  }

  # Part 1 earnings models (small set), scored on ranking who works
  m_ols <- ols_fit(dev[tr, ], vars); oof$ols_earn[te] <- ols_predict(m_ols, d_te) * Y_SCALE
  m_qrf <- rf_fit(dev[tr, ], vars, list(trees = 500, mtry = 2, min_n = 20), seed = 32, threads = th, quantreg = TRUE)
  oof$qrf_earn[te] <- rf_predict(m_qrf, d_te, th) * Y_SCALE
  cat("fold", k, "done\n")
}

# ---- tuning: pick RF setting by mean fold log loss -------------------------------
fold_ll <- sapply(seq_len(nrow(grid)), function(g) mean(sapply(1:K, function(k) ll(rf_oof[fold == k, g], emp[fold == k]))))
best <- which.min(fold_ll)
cat(sprintf("\nRF grid: best mtry=%d, min_n=%d (CV log loss %.4f; range %.4f-%.4f)\n",
            grid$mtry[best], grid$min_n[best], fold_ll[best], min(fold_ll), max(fold_ll)))
oof$rf <- rf_oof[, best]

# ---- per-fold metrics, mean (SE) -------------------------------------------------
per_fold <- function(col) {
  m <- t(sapply(1:K, function(k) { i <- fold == k; clf_metrics(oof[[col]][i], emp[i], oof$base[i]) }))
  data.frame(model = col, metric = colnames(m), mean = colMeans(m), se = apply(m, 2, sd) / sqrt(K))
}
res <- do.call(rbind, lapply(c("base", "logit", "rf"), per_fold))
cat("\n== Employment classifiers (records only), mean over 10 folds (SE) ==\n")
print(reshape(res[, c("model", "metric", "mean")], idvar = "metric", timevar = "model", direction = "wide"), digits = 3, row.names = FALSE)
print(reshape(res[, c("model", "metric", "se")], idvar = "metric", timevar = "model", direction = "wide"), digits = 2, row.names = FALSE)

# ---- earnings predictions as a ranking of who works ------------------------------
cat("\n== AUC for 'worked' using each model's score (pooled out-of-fold) ==\n")
for (s in c("logit", "rf", "ols_earn", "qrf_earn")) cat(sprintf("  %-9s AUC %.3f\n", s, auc(oof[[s]], emp)))

# ---- practical view: the 10% of veterans flagged as least likely to work --------
flag <- function(score) { q <- quantile(score, 0.10); low <- score <= q
  c(flagged = sum(low), nonwork_rate = mean(emp[low] == 0), share_of_all_nonworkers = sum(emp[low] == 0) / sum(emp == 0)) }
cat(sprintf("\nBase non-work rate: %.3f (%d of %d)\n", mean(emp == 0), sum(emp == 0), length(emp)))
cat("Bottom 10% by predicted P(work) / predicted earnings:\n")
print(round(rbind(logit = flag(oof$logit), rf = flag(oof$rf), ols_earn = flag(oof$ols_earn)), 3))

# ---- calibration of the best classifier, by decile -------------------------------
dec <- cut(oof$rf, unique(quantile(oof$rf, 0:10 / 10)), include.lowest = TRUE)
cal <- aggregate(cbind(predicted = oof$rf, observed = emp) ~ dec, FUN = mean)
cat("\nRF calibration by decile of predicted P(work):\n"); print(cal, digits = 3, row.names = FALSE)

# ---- logistic coefficients worth a look (fit on all dev) -------------------------
rec_all <- prep(make_recipe(vars, "linear", transform(dev, y = emp)))
fit_all <- suppressWarnings(glm(y ~ ., data = bake(rec_all, NULL), family = binomial()))
co <- summary(fit_all)$coefficients
keep <- grepl("DRAT|SEX|AGEP|SCHL_X0[1-9]$|SCHL_X1[0-9]$|SCHL_X2[0-4]$|MAR", rownames(co))
cat("\nLogistic (all dev) selected coefficients, odds ratios:\n")
print(data.frame(OR = round(exp(co[keep, 1]), 3), p = signif(co[keep, 4], 2)), row.names = TRUE)

saveRDS(list(oof = oof, emp = emp, fold = fold, grid = grid, fold_ll = fold_ll, res = res),
        file.path("Models", "results", "employment_vs_earnings.rds"))
