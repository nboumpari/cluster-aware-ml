#05_cluster_models.R
#RQ3: does the one global model work equally well in every cluster, and does a model
#trained inside each cluster do better? this is an audit per cluster, not a hunt for
#a higher AUC. xgboost is the main model and the elastic net the check. every model
#is scored on the same test patients of each cluster
#
#needs the rq1 models and predictions from 03_classification.R and the cluster of
#each patient from 04_clustering.R


# 0. packages, paths and settings ----
library(caret)
library(glmnet)
library(xgboost)
library(pROC)

fig_dir = "outputs/figures/R/cluster_models"
tab_dir = "outputs/tables/R"
mod_dir = "outputs/models"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(mod_dir, recursive = TRUE, showWarnings = FALSE)

SEED = 222


# 1. load the data, the clusters and the global models ----
#pick data/processed/classification_data.rds
md = readRDS(file.choose())
md$A1Cresult = factor(md$A1Cresult, ordered = FALSE)
md$max_glu_serum = factor(md$max_glu_serum, ordered = FALSE)

clusters = readRDS(file.path(mod_dir, "rq2_kproto_clusters.rds"))
md$cluster = clusters$cluster[match(md$encounter_id, clusters$encounter_id)]
print(table(md$set, md$cluster))

rq1 = readRDS(file.path(mod_dir, "rq1_predictions.rds"))

drop_cols = c("encounter_id", "age_band", "set", "cluster")
train = md[md$set == "train", !(names(md) %in% drop_cols)]
test = md[md$set == "test", !(names(md) %in% drop_cols)]
cl_train = md$cluster[md$set == "train"]
cl_test = md$cluster[md$set == "test"]
y_train = as.numeric(train$readmit30 == "yes")
y_test = as.numeric(test$readmit30 == "yes")
print(identical(y_test, rq1$y_test))  # same test patients, same order as in 03

#built on everyone so every cluster model gets the same 108 columns, even when a
#level never occurs in a cluster
x_train = model.matrix(readmit30 ~ ., data = train)[, -1]
x_test = model.matrix(readmit30 ~ ., data = test)[, -1]

ks = sort(unique(cl_train))


# 2. models trained inside each cluster ----
#the same tuning as the global models, only on the cluster's training patients:
#5 folds, the 45 elastic net settings, xgboost depth 3 or 5 with early stopping
grid_glmnet = expand.grid(alpha = c(0, 0.5, 1), lambda = 10^seq(-4, -1.5, length.out = 15))
xgb_depths = c(3, 5)

prob = data.frame(global_xgb = rq1$test_prob$xgb, cluster_xgb = NA, global_enet = rq1$test_prob$glmnet, cluster_enet = NA)
tuning = data.frame()
fits_xgb = list()
fits_enet = list()
for (k in ks) {
  rows_tr = cl_train == k
  rows_te = cl_test == k
  set.seed(SEED)
  folds_fit = createFolds(train$readmit30[rows_tr], k = 5, returnTrain = TRUE)
  folds_check = unname(lapply(folds_fit, setdiff, x = 1:sum(rows_tr)))

  ctrl = trainControl(method = "cv", index = folds_fit, classProbs = TRUE, summaryFunction = twoClassSummary)
  set.seed(SEED)
  fit_enet = train(readmit30 ~ ., data = train[rows_tr, ], method = "glmnet", metric = "ROC", trControl = ctrl, tuneGrid = grid_glmnet)
  fits_enet[[k]] = fit_enet
  prob$cluster_enet[rows_te] = predict(fit_enet, newdata = test[rows_te, ], type = "prob")$yes

  d_k = xgb.DMatrix(x_train[rows_tr, ], label = y_train[rows_tr])
  xgb_auc = c()
  xgb_rounds = c()
  for (depth in xgb_depths) {
    params = list(objective = "binary:logistic", eval_metric = "auc", eta = 0.05, max_depth = depth, subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 5)
    set.seed(SEED)
    cv = xgb.cv(params = params, data = d_k, nrounds = 2000, folds = folds_check, early_stopping_rounds = 50, verbose = 0)
    xgb_auc = c(xgb_auc, cv$early_stop$best_score)
    xgb_rounds = c(xgb_rounds, cv$early_stop$best_iteration)
  }
  best = which.max(xgb_auc)
  params_best = list(objective = "binary:logistic", eval_metric = "auc", eta = 0.05, max_depth = xgb_depths[best], subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 5)
  set.seed(SEED)
  fit_xgb = xgb.train(params = params_best, data = d_k, nrounds = xgb_rounds[best], verbose = 0)
  fits_xgb[[k]] = fit_xgb
  prob$cluster_xgb[rows_te] = predict(fit_xgb, xgb.DMatrix(x_test[rows_te, ]))

  tuning = rbind(tuning, data.frame(cluster = k, train_patients = sum(rows_tr), train_readmissions = sum(y_train[rows_tr]), enet_alpha = fit_enet$bestTune$alpha, enet_lambda = fit_enet$bestTune$lambda, enet_cv_auc = max(fit_enet$results$ROC), xgb_depth = xgb_depths[best], xgb_rounds = xgb_rounds[best], xgb_cv_auc = xgb_auc[best]))
  print(paste("cluster", k, "done"))
}
tuning[, c("enet_cv_auc", "xgb_cv_auc")] = round(tuning[, c("enet_cv_auc", "xgb_cv_auc")], 4)
print(tuning, row.names = FALSE)
write.csv(tuning, file.path(tab_dir, "rq3_cluster_tuning.csv"), row.names = FALSE)


# 3. scores per cluster, with bootstrap intervals ----
#each cluster's test patients are resampled 1,000 times. all four models are scored
#on the same resamples, so the cluster minus global differences keep their pairing.
#AUC uses the rank formula, which gives the same value as pROC and keeps the
#bootstrap fast. "all" = every test patient, the cluster models stitched together
models = c("global_xgb", "cluster_xgb", "global_enet", "cluster_enet")
pairs = list(c("cluster_xgb", "global_xgb"), c("cluster_enet", "global_enet"))
B = 1000
results = data.frame()
compare = data.frame()
for (k in c(ks, 0)) {
  if (k == 0) {
    rows = seq_along(y_test)
  } else {
    rows = which(cl_test == k)
  }
  y = y_test[rows]
  boot = list()
  for (m in models) {
    boot[[m]] = matrix(NA, B, 4, dimnames = list(NULL, c("auc", "brier", "cal_int", "cal_slope")))
  }
  set.seed(SEED)
  for (b in 1:B) {
    idx = sample(length(rows), replace = TRUE)
    yb = y[idx]
    n1 = sum(yb)
    n0 = length(yb) - n1
    for (m in models) {
      pb = prob[[m]][rows][idx]
      lp = qlogis(pmin(pmax(pb, 1e-6), 1 - 1e-6))
      boot[[m]][b, "auc"] = (sum(rank(pb)[yb == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
      boot[[m]][b, "brier"] = mean((pb - yb)^2)
      boot[[m]][b, "cal_int"] = coef(glm(yb ~ 1, offset = lp, family = binomial))[1]
      boot[[m]][b, "cal_slope"] = coef(glm(yb ~ lp, family = binomial))[2]
    }
  }

  for (m in models) {
    p = prob[[m]][rows]
    n1 = sum(y)
    n0 = length(y) - n1
    o = order(p, decreasing = TRUE)
    y_sorted = y[o]
    lp = qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
    ci = apply(boot[[m]], 2, quantile, probs = c(0.025, 0.975))
    results = rbind(results, data.frame(cluster = ifelse(k == 0, "all", k), model = m, test_patients = length(y), readmissions = n1, observed = mean(y), mean_predicted = mean(p),
      roc_auc = (sum(rank(p)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), auc_low = ci[1, "auc"], auc_high = ci[2, "auc"],
      pr_auc = sum((cumsum(y_sorted) / seq_along(y_sorted))[y_sorted == 1]) / n1,
      brier = mean((p - y)^2), brier_low = ci[1, "brier"], brier_high = ci[2, "brier"],
      cal_intercept = as.numeric(coef(glm(y ~ 1, offset = lp, family = binomial))[1]), cal_int_low = ci[1, "cal_int"], cal_int_high = ci[2, "cal_int"],
      cal_slope = as.numeric(coef(glm(y ~ lp, family = binomial))[2]), cal_slope_low = ci[1, "cal_slope"], cal_slope_high = ci[2, "cal_slope"], row.names = NULL))
  }

  for (pr in pairs) {
    d_auc = boot[[pr[1]]][, "auc"] - boot[[pr[2]]][, "auc"]
    d_brier = boot[[pr[1]]][, "brier"] - boot[[pr[2]]][, "brier"]
    tst = roc.test(roc(y, prob[[pr[1]]][rows], quiet = TRUE), roc(y, prob[[pr[2]]][rows], quiet = TRUE), method = "delong", paired = TRUE)
    compare = rbind(compare, data.frame(cluster = ifelse(k == 0, "all", k), comparison = paste(pr[1], "minus", pr[2]),
      auc_diff = as.numeric(tst$roc1$auc - tst$roc2$auc), auc_diff_low = quantile(d_auc, 0.025), auc_diff_high = quantile(d_auc, 0.975), delong_p = tst$p.value,
      brier_diff = mean((prob[[pr[1]]][rows] - y)^2) - mean((prob[[pr[2]]][rows] - y)^2), brier_diff_low = quantile(d_brier, 0.025), brier_diff_high = quantile(d_brier, 0.975), row.names = NULL))
  }
  print(paste("scores for cluster", ifelse(k == 0, "all", k), "done"))
}

#holm over the four clusters, separately for xgboost and for the elastic net
compare$delong_p_holm = NA
for (pr in pairs) {
  rows = compare$comparison == paste(pr[1], "minus", pr[2]) & compare$cluster != "all"
  compare$delong_p_holm[rows] = p.adjust(compare$delong_p[rows], method = "holm")
}

results[, -(1:2)] = round(results[, -(1:2)], 4)
compare[, -(1:2)] = round(compare[, -(1:2)], 4)
print(results, row.names = FALSE)
print(compare, row.names = FALSE)
write.csv(results, file.path(tab_dir, "rq3_cluster_results.csv"), row.names = FALSE)
write.csv(compare, file.path(tab_dir, "rq3_cluster_compare.csv"), row.names = FALSE)


# 4. the global xgboost at its own threshold, per cluster ----
#one threshold for everyone flags patients at a different rate in each cluster. this
#shows whether the high risk clusters are flagged in line with their risk
thr = rq1$thresholds["xgb"]
audit = data.frame()
for (k in ks) {
  rows = cl_test == k
  pred_yes = prob$global_xgb[rows] >= thr
  y = y_test[rows]
  audit = rbind(audit, data.frame(cluster = k, flagged = mean(pred_yes), sensitivity = sum(pred_yes & y == 1) / sum(y == 1), specificity = sum(!pred_yes & y == 0) / sum(y == 0), precision = sum(pred_yes & y == 1) / sum(pred_yes), observed = mean(y), mean_predicted = mean(prob$global_xgb[rows])))
}
audit[, -1] = round(audit[, -1], 4)
print(thr)
print(audit, row.names = FALSE)
write.csv(audit, file.path(tab_dir, "rq3_global_threshold_audit.csv"), row.names = FALSE)


# 5. figures ----
model_cols = c("gray25", "#4C72B0", "gray60", "#8FA9D1")
model_names = c("global xgboost", "cluster xgboost", "global elastic net", "cluster elastic net")

#AUC with 95% bootstrap intervals, one group of four points per cluster
#png(file.path(fig_dir, "rq3_auc_by_cluster.png"), width = 1000, height = 700, res = 130)
r = results[results$cluster != "all", ]
xpos = as.numeric(r$cluster) + rep(c(-0.24, -0.08, 0.08, 0.24), length(ks))
plot(xpos, r$roc_auc, ylim = range(c(r$auc_low, r$auc_high)), xlim = c(0.6, length(ks) + 0.4), xaxt = "n", pch = 19, col = model_cols[match(r$model, models)], xlab = "cluster", ylab = "ROC AUC (95% bootstrap interval)", main = "discrimination in each cluster, test patients")
segments(xpos, r$auc_low, xpos, r$auc_high, col = model_cols[match(r$model, models)], lwd = 2)
axis(1, at = ks, labels = ks)
abline(h = results$roc_auc[results$cluster == "all" & results$model == "global_xgb"], lty = 2, col = "gray50")
legend("bottomleft", model_names, col = model_cols, pch = 19, lwd = 2, bty = "n", cex = 0.8)
#dev.off()

#calibration by risk decile inside each cluster, global vs cluster xgboost
#png(file.path(fig_dir, "rq3_calibration_by_cluster.png"), width = 1100, height = 1000, res = 130)
par(mfrow = c(2, 2))
for (k in ks) {
  rows = cl_test == k
  lim = c(0, 0.35)
  plot(NA, xlim = lim, ylim = lim, xlab = "mean predicted risk", ylab = "observed readmission rate", main = paste("cluster", k))
  abline(0, 1, lty = 2, col = "gray50")
  for (m in c("global_xgb", "cluster_xgb")) {
    p = prob[[m]][rows]
    decile = cut(p, unique(quantile(p, seq(0, 1, 0.1))), include.lowest = TRUE)
    points(tapply(p, decile, mean), tapply(y_test[rows], decile, mean), col = model_cols[match(m, models)], pch = 19, type = "b", lwd = 1.5)
  }
  legend("topleft", model_names[1:2], col = model_cols[1:2], pch = 19, bty = "n", cex = 0.8)
}
par(mfrow = c(1, 1))
#dev.off()


# 6. save ----
saveRDS(list(fits_xgb = fits_xgb, fits_enet = fits_enet, prob = prob, cl_test = cl_test, y_test = y_test, tuning = tuning), file.path(mod_dir, "rq3_cluster_models.rds"))
