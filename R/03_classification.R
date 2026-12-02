#03_classification.R
#RQ1: how well can one global model predict 30 day readmission? logistic
#regression, elastic net, random forest and xgboost, all fit on the same training
#patients and scored on the same test patients.
#
#no resampling: it pushes the probabilities too high (van den Goorbergh et al. 2022),
#and the cluster audit later needs them calibrated. the threshold is picked on the
#training data instead. all models share the same 5 CV folds, the test set is used once
#
#saves classification_results.csv and shap_global.csv to outputs/tables/R/, and the
#models, probabilities and shap values to outputs/models/ for the cluster analysis


# 0. packages, paths and settings ----
#caret's xgbTree is broken with xgboost 3.x, so xgboost is fit on its own
library(caret)
library(glmnet)
library(randomForest)
library(xgboost)
library(pROC)

fig_dir = "outputs/figures/R/classification"
tab_dir = "outputs/tables/R"
mod_dir = "outputs/models"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(mod_dir, recursive = TRUE, showWarnings = FALSE)

SEED = 222  #same seed as the preprocessing


# 1. load the classification table ----
#pick data/processed/classification_data.rds
md = readRDS(file.choose())
print(dim(md))

# 2. train and test ----
#as ordered factors these would become polynomial contrasts, which are hard to read
md$A1Cresult = factor(md$A1Cresult, ordered = FALSE)
md$max_glu_serum = factor(md$max_glu_serum, ordered = FALSE)

#age_band is only for a possible future sensitivity check
drop_cols = c("encounter_id", "age_band", "set")
train = md[md$set == "train", !(names(md) %in% drop_cols)]
test = md[md$set == "test", !(names(md) %in% drop_cols)]
print(nrow(train))
print(nrow(test))
print(round(mean(train$readmit30 == "yes") * 100, 2))
print(round(mean(test$readmit30 == "yes") * 100, 2))
print(ncol(train) - 1)  # features

y_train = as.numeric(train$readmit30 == "yes")
y_test = as.numeric(test$readmit30 == "yes")


# 3. the five folds, shared by all four models ----
#createFolds keeps ~9% readmitted in every fold. caret wants the rows to fit on,
#xgboost the rows to check on, so section 7 flips them
set.seed(SEED)
folds_fit = createFolds(train$readmit30, k = 5, returnTrain = TRUE)

#the out of fold probabilities are needed for the threshold
ctrl = trainControl(method = "cv", index = folds_fit, classProbs = TRUE, summaryFunction = twoClassSummary, savePredictions = "final")


# 4. model 1: logistic regression ----
#nothing to tune, the CV is for the out of fold probabilities
set.seed(SEED)
fit_lr = train(readmit30 ~ ., data = train, method = "glm", family = binomial, metric = "ROC", trControl = ctrl)
print(round(fit_lr$results$ROC, 4))  # CV AUC


# 5. model 2: elastic net (glmnet) ----
grid_glmnet = expand.grid(alpha = c(0, 0.5, 1), lambda = 10^seq(-4, -1.5, length.out = 15))
set.seed(SEED)
fit_glmnet = train(readmit30 ~ ., data = train, method = "glmnet", metric = "ROC", trControl = ctrl, tuneGrid = grid_glmnet)
print(fit_glmnet$bestTune)
print(round(max(fit_glmnet$results$ROC), 4))  # CV AUC


# 6. model 3: random forest ----
#200 trees is enough for the AUC to settle. this is the slow one
grid_rf = data.frame(mtry = c(6, 12, 20))
set.seed(SEED)
fit_rf = train(readmit30 ~ ., data = train, method = "rf", metric = "ROC", trControl = ctrl, tuneGrid = grid_rf, ntree = 200)
print(fit_rf$bestTune)
print(round(max(fit_rf$results$ROC), 4))  # CV AUC


# 7. model 4: xgboost, fitted outside caret ----
#train and test have the same factor levels, so they get the same columns
x_train = model.matrix(readmit30 ~ ., data = train)[, -1]
x_test = model.matrix(readmit30 ~ ., data = test)[, -1]
print(identical(colnames(x_train), colnames(x_test)))
d_train = xgb.DMatrix(x_train, label = y_train)

#xgb.cv wants the rows to check on, not the rows to fit on. lapply runs
#setdiff(1:nrow(train), fold) on each of the 5 folds
folds_check = unname(lapply(folds_fit, setdiff, x = 1:nrow(train)))

#early stopping picks the number of trees. small eta and row/column sampling against overfitting
xgb_depths = c(3, 5)
xgb_auc = c()
xgb_rounds = c()
xgb_oof = list()
for (depth in xgb_depths) {
  params = list(objective = "binary:logistic", eval_metric = "auc", eta = 0.05, max_depth = depth, subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 5)
  set.seed(SEED)
  cv = xgb.cv(params = params, data = d_train, nrounds = 2000, folds = folds_check, early_stopping_rounds = 50, verbose = 0, prediction = TRUE)
  xgb_auc = c(xgb_auc, cv$early_stop$best_score)
  xgb_rounds = c(xgb_rounds, cv$early_stop$best_iteration)
  xgb_oof[[length(xgb_oof) + 1]] = cv$cv_predict$pred
}
print(data.frame(depth = xgb_depths, cv_auc = round(xgb_auc, 4), rounds = xgb_rounds))

#refit on all training patients with the better depth
best = which.max(xgb_auc)
params_best = list(objective = "binary:logistic", eval_metric = "auc", eta = 0.05, max_depth = xgb_depths[best], subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 5)
set.seed(SEED)
fit_xgb = xgb.train(params = params_best, data = d_train, nrounds = xgb_rounds[best], verbose = 0)
print(xgb_depths[best])
print(round(xgb_auc[best], 4))  # CV AUC


# 8. collect the probabilities ----
#caret's out of fold rows come shuffled, rowIndex puts them back in order
models = c("lr", "glmnet", "rf", "xgb")
model_names = c("logistic regression", "elastic net", "random forest", "xgboost")

oof = data.frame(lr = rep(NA, nrow(train)), glmnet = NA, rf = NA, xgb = NA)
oof$lr[fit_lr$pred$rowIndex] = fit_lr$pred$yes
oof$glmnet[fit_glmnet$pred$rowIndex] = fit_glmnet$pred$yes
oof$rf[fit_rf$pred$rowIndex] = fit_rf$pred$yes
oof$xgb = xgb_oof[[best]]

prob = data.frame(lr = predict(fit_lr, newdata = test, type = "prob")$yes)
prob$glmnet = predict(fit_glmnet, newdata = test, type = "prob")$yes
prob$rf = predict(fit_rf, newdata = test, type = "prob")$yes
prob$xgb = predict(fit_xgb, xgb.DMatrix(x_test))
print(round(colMeans(prob), 4))  # should sit near the 8.9% observed


# 9. pick a threshold for each model, on the training patients only ----
#without resampling the probabilities stay near 9%, so 0.5 would flag almost nobody.
#best F1 on the out of fold probabilities, so the test set plays no part
cuts = seq(0.02, 0.60, by = 0.005)
thresholds = c()
for (m in models) {
  #one column per cut, TRUE where the patient is flagged at that cut
  pred_yes = outer(oof[[m]], cuts, ">=")
  tp = colSums(pred_yes & y_train == 1)
  fp = colSums(pred_yes & y_train == 0)
  fn = sum(y_train) - tp
  f1 = 2 * tp / (2 * tp + fp + fn)
  thresholds = c(thresholds, cuts[which.max(f1)])
}
names(thresholds) = models
print(thresholds)


# 10. score every model on the test patients ----
results = data.frame()
for (i in 1:length(models)) {
  p = prob[[models[i]]]

  roc_m = roc(y_test, p, quiet = TRUE)
  ci_m = ci.auc(roc_m)

  #average precision: walk down the list sorted by risk and average the precision
  #at every readmitted patient
  o = order(p, decreasing = TRUE)
  y_sorted = y_test[o]
  precision_at = cumsum(y_sorted) / seq_along(y_sorted)
  pr_auc = sum(precision_at[y_sorted == 1]) / sum(y_sorted)

  brier = mean((p - y_test)^2)

  #the offset holds the slope at 1, so the intercept only shows if the risk is too
  #high or too low overall
  lp = qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  cal_int = coef(glm(y_test ~ 1, offset = lp, family = binomial))[1]
  cal_slope = coef(glm(y_test ~ lp, family = binomial))[2]

  pred_yes = p >= thresholds[i]
  tp = sum(pred_yes & y_test == 1)
  fp = sum(pred_yes & y_test == 0)
  tn = sum(!pred_yes & y_test == 0)
  fn = sum(!pred_yes & y_test == 1)

  results = rbind(results, data.frame(model = model_names[i], roc_auc = as.numeric(ci_m[2]), auc_low = as.numeric(ci_m[1]), auc_high = as.numeric(ci_m[3]), pr_auc = pr_auc, brier = brier, cal_intercept = as.numeric(cal_int), cal_slope = as.numeric(cal_slope), threshold = thresholds[i], sensitivity = tp / (tp + fn), specificity = tn / (tn + fp), precision = tp / (tp + fp), f1 = 2 * tp / (2 * tp + fp + fn)))
}
results[, -1] = round(results[, -1], 4)
print(results, row.names = FALSE)
print(round(mean(y_test), 4))  # PR AUC baseline

write.csv(results, file.path(tab_dir, "classification_results.csv"), row.names = FALSE)

#paired delong test, since every model scores the same test patients. holm for the
#three comparisons
roc_xgb = roc(y_test, prob$xgb, quiet = TRUE)
delong = data.frame()
for (m in c("lr", "glmnet", "rf")) {
  roc_other = roc(y_test, prob[[m]], quiet = TRUE)
  tst = roc.test(roc_xgb, roc_other, method = "delong", paired = TRUE)
  delong = rbind(delong, data.frame(xgboost_vs = model_names[models == m], auc_difference = as.numeric(auc(roc_xgb) - auc(roc_other)), p_value = tst$p.value))
}
delong$p_holm = p.adjust(delong$p_value, method = "holm")
delong[, -1] = round(delong[, -1], 4)
print(delong, row.names = FALSE)
write.csv(delong, file.path(tab_dir, "delong_tests.csv"), row.names = FALSE)


# 11. figures ----
model_cols = c("gray60", "#8FA9D1", "gray25", "#3B5E99")

#png(file.path(fig_dir, "roc_curves.png"), width = 900, height = 850, res = 130)
plot(roc(y_test, prob$lr, quiet = TRUE), col = model_cols[1], lwd = 2, legacy.axes = TRUE, main = "ROC curves on the test patients")
for (i in 2:length(models)) {
  lines(roc(y_test, prob[[models[i]]], quiet = TRUE), col = model_cols[i], lwd = 2)
}
legend("bottomright", paste0(model_names, " (AUC ", formatC(results$roc_auc, format = "f", digits = 3), ")"), col = model_cols, lwd = 2, bty = "n", cex = 0.85)
#dev.off()

#the dashed line is the readmission rate
#png(file.path(fig_dir, "pr_curves.png"), width = 900, height = 850, res = 130)
plot(NA, xlim = c(0, 1), ylim = c(0, 0.5), xlab = "recall", ylab = "precision", main = "precision recall curves on the test patients")
for (i in 1:length(models)) {
  o = order(prob[[models[i]]], decreasing = TRUE)
  y_sorted = y_test[o]
  lines(cumsum(y_sorted) / sum(y_sorted), cumsum(y_sorted) / seq_along(y_sorted), col = model_cols[i], lwd = 2)
}
abline(h = mean(y_test), lty = 2, col = "gray50")
legend("topright", paste0(model_names, " (PR AUC ", formatC(results$pr_auc, format = "f", digits = 3), ")"), col = model_cols, lwd = 2, bty = "n", cex = 0.85)
#dev.off()

#png(file.path(fig_dir, "calibration.png"), width = 900, height = 850, res = 130)
plot(NA, xlim = c(0, 0.35), ylim = c(0, 0.35), xlab = "mean predicted risk", ylab = "observed readmission rate", main = "calibration on the test patients (deciles)")
abline(0, 1, lty = 2, col = "gray50")
for (i in 1:length(models)) {
  p = prob[[models[i]]]
  decile = cut(p, quantile(p, seq(0, 1, 0.1)), include.lowest = TRUE)
  points(tapply(p, decile, mean), tapply(y_test, decile, mean), col = model_cols[i], pch = 19, type = "b", lwd = 1.5)
}
legend("topleft", model_names, col = model_cols, pch = 19, lwd = 1.5, bty = "n", cex = 0.85)
#dev.off()

#gain splits a factor over its 0/1 columns, section 12 has the shap picture
imp = xgb.importance(model = fit_xgb)
top = imp[1:15, ]
#png(file.path(fig_dir, "xgb_importance.png"), width = 1000, height = 850, res = 130)
par(mar = c(4.5, 13, 3, 1))
b = barplot(rev(top$Gain), names.arg = rev(top$Feature), horiz = TRUE, las = 1, col = "gray25", border = "white", xlim = c(0, max(top$Gain) * 1.2), xlab = "gain", main = "xgboost: the 15 most important columns", cex.names = 0.8)
text(rev(top$Gain), b, formatC(rev(top$Gain), format = "f", digits = 3), pos = 4, cex = 0.7)
par(mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()


# 12. shap values for xgboost ----
#each test patient's prediction split into one piece per column (log odds), so it
#also shows which way a column pushes the risk
shap = predict(fit_xgb, xgb.DMatrix(x_test), predcontrib = TRUE)
print(dim(shap))
print(round(max(abs(rowSums(shap) - qlogis(prob$xgb))), 6))  # should be 0
shap_base = shap[1, "(Intercept)"]
shap = shap[, colnames(shap) != "(Intercept)"]
print(round(plogis(shap_base), 4))  # baseline risk

#one value per original variable instead of one per 0/1 column, easier to compare
#between clusters later
col_var = attr(model.matrix(readmit30 ~ ., data = test), "assign")[-1]
var_names = attr(terms(readmit30 ~ ., data = test), "term.labels")
#rowsum adds up rows by group, so the columns get flipped to rows and back
shap_var = t(rowsum(t(shap), col_var))
colnames(shap_var) = var_names

shap_imp = sort(colMeans(abs(shap_var)), decreasing = TRUE)
print(round(shap_imp, 4))
write.csv(data.frame(variable = names(shap_imp), mean_abs_shap = round(shap_imp, 5)), file.path(tab_dir, "shap_global.csv"), row.names = FALSE)

top_var = shap_imp[1:15]
#png(file.path(fig_dir, "shap_importance.png"), width = 1000, height = 850, res = 130)
par(mar = c(4.5, 11, 3, 1))
b = barplot(rev(top_var), horiz = TRUE, las = 1, col = "gray25", border = "white", xlim = c(0, max(top_var) * 1.2), xlab = "mean |shap| (log odds)", main = "xgboost: the 15 variables that move the risk most", cex.names = 0.8)
text(rev(top_var), b, formatC(rev(top_var), format = "f", digits = 3), pos = 4, cex = 0.7)
par(mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()

#this one stays at the 0/1 column level, a whole factor has no single value to color by
col_imp = sort(colMeans(abs(shap)), decreasing = TRUE)
top_cols = names(col_imp)[1:15]
pal = colorRampPalette(c("gray70", "#3B5E99"))(100)
set.seed(SEED)  #the vertical jitter is random
#png(file.path(fig_dir, "shap_summary.png"), width = 1100, height = 900, res = 130)
par(mar = c(4.5, 13, 3, 1))
plot(NA, xlim = range(shap[, top_cols]), ylim = c(0.5, 15.5), yaxt = "n", xlab = "shap value (log odds)", ylab = "", main = "xgboost: how each column moves the risk")
axis(2, at = 15:1, labels = top_cols, las = 1, cex.axis = 0.8)
abline(v = 0, col = "gray60")
for (k in 1:15) {
  v = x_test[, top_cols[k]]
  #ranks so the skewed counts still spread over the whole color scale
  r = rank(v)
  r = (r - min(r)) / max(max(r) - min(r), 1)
  points(shap[, top_cols[k]], 16 - k + runif(length(v), -0.35, 0.35), pch = 16, cex = 0.3, col = adjustcolor(pal[1 + round(r * 99)], 0.4))
}
legend("bottomright", c("low value", "high value"), col = c("gray70", "#3B5E99"), pch = 16, bty = "n", cex = 0.8)
par(mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()


# 13. save the models and the probabilities ----
#the cluster analysis compares this global model with the per cluster ones
saveRDS(fit_lr, file.path(mod_dir, "rq1_lr.rds"))
saveRDS(fit_glmnet, file.path(mod_dir, "rq1_glmnet.rds"))
saveRDS(fit_rf, file.path(mod_dir, "rq1_rf.rds"))
saveRDS(fit_xgb, file.path(mod_dir, "rq1_xgb.rds"))
saveRDS(list(test_prob = prob, oof_prob = oof, thresholds = thresholds, y_test = y_test, y_train = y_train, folds_fit = folds_fit, xgb_params = params_best, xgb_rounds = xgb_rounds[best]), file.path(mod_dir, "rq1_predictions.rds"))
saveRDS(list(shap = shap, shap_var = shap_var, base = shap_base), file.path(mod_dir, "rq1_xgb_shap.rds"))
print(list.files(mod_dir, pattern = "^rq1_"))
