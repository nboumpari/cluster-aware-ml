#06_cluster_shap.R
#RQ4: are the risk drivers the same in every cluster? SHAP values of the global
#xgboost on each cluster's test patients, and of the xgboost trained inside each
#cluster on the same patients. the elastic net weights are the check
#
#needs rq1_xgb_shap.rds and rq1_glmnet.rds from 03_classification.R and
#rq3_cluster_models.rds from 05_cluster_models.R


# 0. packages, paths and settings ----
library(xgboost)
library(glmnet)

fig_dir = "outputs/figures/R/cluster_shap"
tab_dir = "outputs/tables/R"
mod_dir = "outputs/models"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)


# 1. load ----
#pick data/processed/classification_data.rds
md = readRDS(file.choose())
md$A1Cresult = factor(md$A1Cresult, ordered = FALSE)
md$max_glu_serum = factor(md$max_glu_serum, ordered = FALSE)
test = md[md$set == "test", !(names(md) %in% c("encounter_id", "age_band", "set"))]

mm = model.matrix(readmit30 ~ ., data = test)
x_test = mm[, -1]
col_var = attr(mm, "assign")[-1]
var_names = attr(terms(readmit30 ~ ., data = test), "term.labels")

rq1_shap = readRDS(file.path(mod_dir, "rq1_xgb_shap.rds"))
rq3 = readRDS(file.path(mod_dir, "rq3_cluster_models.rds"))
cl_test = rq3$cl_test
ks = sort(unique(cl_test))
print(identical(rq3$y_test, as.numeric(test$readmit30 == "yes")))  # same test patients, same order


# 2. importance per cluster ----
#mean absolute shap of each feature: the global model on all test patients, the
#global model inside each cluster, and each cluster's own model on the same patients
imp = data.frame(variable = var_names, global_all = colMeans(abs(rq1_shap$shap_var)))
shap_cluster = list()
for (k in ks) {
  rows = cl_test == k
  imp[[paste0("global_c", k)]] = colMeans(abs(rq1_shap$shap_var[rows, ]))
  s = predict(rq3$fits_xgb[[k]], xgb.DMatrix(x_test[rows, ]), predcontrib = TRUE)
  s = s[, colnames(s) != "(Intercept)"]
  shap_cluster[[k]] = t(rowsum(t(s), col_var))
  colnames(shap_cluster[[k]]) = var_names
  imp[[paste0("cluster_c", k)]] = colMeans(abs(shap_cluster[[k]]))
}
imp = imp[order(-imp$global_all), ]
imp[, -1] = round(imp[, -1], 4)
print(head(imp, 15), row.names = FALSE)
write.csv(imp, file.path(tab_dir, "rq4_shap_importance.csv"), row.names = FALSE)

#rank of each feature, 1 = moves the risk most
ranks = imp
for (col in names(imp)[-1]) {
  ranks[[col]] = rank(-imp[[col]])
}
print(head(ranks, 15), row.names = FALSE)

#how alike two orderings are: spearman correlation over the 34 features, and how
#many of the 10 most important features they share
agree = data.frame()
top10_all = imp$variable[order(-imp$global_all)][1:10]
for (k in ks) {
  g = imp[[paste0("global_c", k)]]
  own = imp[[paste0("cluster_c", k)]]
  top10_g = imp$variable[order(-g)][1:10]
  top10_own = imp$variable[order(-own)][1:10]
  agree = rbind(agree, data.frame(cluster = k, rho_global_in_cluster_vs_all = cor(g, imp$global_all, method = "spearman"), top10_shared_with_all = length(intersect(top10_g, top10_all)), rho_cluster_model_vs_global = cor(own, g, method = "spearman"), top10_shared_with_global = length(intersect(top10_own, top10_g))))
}
agree[, c(2, 4)] = round(agree[, c(2, 4)], 3)
print(agree, row.names = FALSE)
write.csv(agree, file.path(tab_dir, "rq4_shap_agreement.csv"), row.names = FALSE)


# 3. which way the features push each cluster ----
#mean signed shap of the global model inside each cluster: how far each feature moves
#the cluster's average log odds away from the baseline. they add up to the cluster's
#average prediction minus the baseline
signed = data.frame(variable = var_names)
for (k in ks) {
  signed[[paste0("c", k)]] = colMeans(rq1_shap$shap_var[cl_test == k, ])
}
signed = signed[match(imp$variable, signed$variable), ]
signed[, -1] = round(signed[, -1], 4)
print(head(signed, 15), row.names = FALSE)
print(round(colSums(signed[, -1]), 3))  # total shift from the baseline, log odds
write.csv(signed, file.path(tab_dir, "rq4_shap_direction.csv"), row.names = FALSE)


# 4. elastic net weights per cluster ----
#the weights of the global elastic net against those of each cluster's elastic net,
#on the same 108 columns
fit_global = readRDS(file.path(mod_dir, "rq1_glmnet.rds"))
b_global = as.matrix(coef(fit_global$finalModel, s = fit_global$bestTune$lambda))[-1, 1]
enet = data.frame(column = names(b_global), global = b_global, row.names = NULL)
for (k in ks) {
  fit_k = rq3$fits_enet[[k]]
  b = as.matrix(coef(fit_k$finalModel, s = fit_k$bestTune$lambda))[-1, 1]
  enet[[paste0("c", k)]] = b[enet$column]
}
print(colSums(enet[, -1] != 0))  # columns kept (nonzero weight)
for (k in ks) {
  print(round(cor(enet$global, enet[[paste0("c", k)]]), 3))  # correlation with the global weights
}
enet[, -1] = round(enet[, -1], 4)
write.csv(enet, file.path(tab_dir, "rq4_enet_weights.csv"), row.names = FALSE)


# 5. figures ----
clust_cols = c("#3B5E99", "#8FA9D1", "gray35", "gray70")
top = imp[1:15, ]

#png(file.path(fig_dir, "rq4_global_shap_by_cluster.png"), width = 1000, height = 850, res = 130)
par(mar = c(4.5, 11, 3, 1))
plot(NA, xlim = c(0, max(top[, c("global_all", paste0("global_c", ks))]) * 1.05), ylim = c(0.5, 15.5), yaxt = "n", xlab = "mean |shap| (log odds)", ylab = "", main = "global xgboost: importance inside each cluster")
axis(2, at = 15:1, labels = top$variable, las = 1, cex.axis = 0.8)
abline(h = 1:15, col = "gray90")
points(top$global_all, 15:1, pch = 4, cex = 1.2, lwd = 2)
for (k in ks) {
  points(top[[paste0("global_c", k)]], 15:1, pch = 19, col = clust_cols[k])
}
legend("bottomright", c("all test patients", paste("cluster", ks)), pch = c(4, rep(19, length(ks))), col = c("black", clust_cols[ks]), bty = "n", cex = 0.8)
par(mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()

#png(file.path(fig_dir, "rq4_cluster_model_shap.png"), width = 1000, height = 850, res = 130)
par(mar = c(4.5, 11, 3, 1))
plot(NA, xlim = c(0, max(top[, c("global_all", paste0("cluster_c", ks))]) * 1.05), ylim = c(0.5, 15.5), yaxt = "n", xlab = "mean |shap| (log odds)", ylab = "", main = "each cluster's own xgboost: importance")
axis(2, at = 15:1, labels = top$variable, las = 1, cex.axis = 0.8)
abline(h = 1:15, col = "gray90")
points(top$global_all, 15:1, pch = 4, cex = 1.2, lwd = 2)
for (k in ks) {
  points(top[[paste0("cluster_c", k)]], 15:1, pch = 19, col = clust_cols[k])
}
legend("bottomright", c("global model, all patients", paste("cluster", ks, "model")), pch = c(4, rep(19, length(ks))), col = c("black", clust_cols[ks]), bty = "n", cex = 0.8)
par(mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()

saveRDS(list(shap_cluster = shap_cluster, imp = imp, signed = signed, agree = agree, enet = enet), file.path(mod_dir, "rq4_cluster_shap.rds"))
