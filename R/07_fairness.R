#07_fairness.R
#does the model work equally well for every group of patients? race, gender and age,
#over all test patients and inside each cluster. for each group: discrimination (AUC),
#calibration (observed over expected readmissions, and the slope), and at the
#threshold the share of readmissions found (true positive rate) and the share of
#patients without a readmission who get flagged anyway (false positive rate)
#
#needs rq1_predictions.rds from 03_classification.R and rq3_cluster_models.rds from
#05_cluster_models.R


# 0. paths and settings ----
fig_dir = "outputs/figures/R/fairness"
tab_dir = "outputs/tables/R"
mod_dir = "outputs/models"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

SEED = 222


# 1. load and build the groups ----
#pick data/processed/classification_data.rds
md = readRDS(file.choose())
test = md[md$set == "test", ]

rq1 = readRDS(file.path(mod_dir, "rq1_predictions.rds"))
rq3 = readRDS(file.path(mod_dir, "rq3_cluster_models.rds"))
prob = rq3$prob
y_test = rq3$y_test
cl_test = rq3$cl_test
print(identical(y_test, as.numeric(test$readmit30 == "yes")))  # same test patients, same order

#asian, hispanic and other have 11 to 21 readmissions each in test, too few on their
#own, so they are joined. missing race stays apart, it is a group worth checking
#even though it is small
race_group = as.character(test$race)
race_group[race_group %in% c("Asian", "Hispanic", "Other")] = "Other"
age_group = ifelse(test$age_mid < 50, "under 50", ifelse(test$age_mid < 70, "50 to 69", ifelse(test$age_mid < 80, "70 to 79", "80 and over")))
groups = data.frame(race = factor(race_group, levels = c("Caucasian", "AfricanAmerican", "Other", "Missing")), gender = test$gender, age = factor(age_group, levels = c("under 50", "50 to 69", "70 to 79", "80 and over")))
for (g in names(groups)) {
  print(table(groups[[g]], y_test))
}

#the cluster xgboost has no threshold of its own, so it only gets AUC and calibration
models = c("global_xgb", "cluster_xgb", "global_enet")
thresholds = c(global_xgb = as.numeric(rq1$thresholds["xgb"]), cluster_xgb = NA, global_enet = as.numeric(rq1$thresholds["glmnet"]))
print(thresholds)


# 2. metrics per group, with bootstrap intervals ----
#scope 0 is all test patients, 1 to 4 one cluster. inside a cluster only race and
#gender are checked, the age groups get too small. a group with fewer than 50
#readmissions is marked small: its numbers are shown but should be read with care.
#O/E is observed over expected readmissions, 1 means the risk is right on average
B = 1000
fair = data.frame()
set.seed(SEED)
for (scope in c(0, sort(unique(cl_test)))) {
  if (scope == 0) {
    in_scope = rep(TRUE, length(y_test))
    attrs = c("race", "gender", "age")
  } else {
    in_scope = cl_test == scope
    attrs = c("race", "gender")
  }
  for (a in attrs) {
    for (lev in levels(groups[[a]])) {
      rows = which(in_scope & groups[[a]] == lev)
      y = y_test[rows]
      if (sum(y) < 5) next
      for (m in models) {
        p = prob[[m]][rows]
        n1 = sum(y)
        n0 = length(y) - n1
        lp = qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
        thr = thresholds[m]
        boot = matrix(NA, B, 4, dimnames = list(NULL, c("auc", "oe", "tpr", "fpr")))
        for (b in 1:B) {
          idx = sample(length(rows), replace = TRUE)
          yb = y[idx]
          pb = p[idx]
          boot[b, "auc"] = (sum(rank(pb)[yb == 1]) - sum(yb) * (sum(yb) + 1) / 2) / (sum(yb) * sum(1 - yb))
          boot[b, "oe"] = mean(yb) / mean(pb)
          if (!is.na(thr)) {
            boot[b, "tpr"] = mean(pb[yb == 1] >= thr)
            boot[b, "fpr"] = mean(pb[yb == 0] >= thr)
          }
        }
        ci = apply(boot, 2, quantile, probs = c(0.025, 0.975), na.rm = TRUE)
        fair = rbind(fair, data.frame(scope = ifelse(scope == 0, "all", paste("cluster", scope)), attribute = a, group = lev, model = m, patients = length(y), readmissions = n1, small = n1 < 50,
          observed = mean(y), mean_predicted = mean(p),
          auc = (sum(rank(p)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), auc_low = ci[1, "auc"], auc_high = ci[2, "auc"],
          oe = mean(y) / mean(p), oe_low = ci[1, "oe"], oe_high = ci[2, "oe"],
          cal_slope = as.numeric(coef(glm(y ~ lp, family = binomial))[2]),
          flagged = ifelse(is.na(thr), NA, mean(p >= thr)),
          tpr = ifelse(is.na(thr), NA, mean(p[y == 1] >= thr)), tpr_low = ci[1, "tpr"], tpr_high = ci[2, "tpr"],
          fpr = ifelse(is.na(thr), NA, mean(p[y == 0] >= thr)), fpr_low = ci[1, "fpr"], fpr_high = ci[2, "fpr"],
          precision = ifelse(is.na(thr), NA, sum(p >= thr & y == 1) / sum(p >= thr)), row.names = NULL))
      }
    }
  }
  print(paste("scope", scope, "done"))
}
num_cols = sapply(fair, is.numeric)
fair[num_cols] = round(fair[num_cols], 4)
write.csv(fair, file.path(tab_dir, "fairness_by_group.csv"), row.names = FALSE)
print(fair[fair$scope == "all" & fair$model == "global_xgb", c("attribute", "group", "patients", "readmissions", "small", "observed", "mean_predicted", "auc", "auc_low", "auc_high", "oe", "oe_low", "oe_high", "cal_slope", "flagged", "tpr", "fpr", "precision")], row.names = FALSE)


# 3. gaps between groups ----
#the largest minus the smallest value across the groups of one attribute, leaving
#out the small groups. a TPR gap is the equal opportunity difference, a FPR gap
#means some groups get more false alarms
gaps = data.frame()
for (s in unique(fair$scope)) {
  for (a in unique(fair$attribute[fair$scope == s])) {
    for (m in models) {
      f = fair[fair$scope == s & fair$attribute == a & fair$model == m & !fair$small, ]
      if (nrow(f) < 2) next
      gaps = rbind(gaps, data.frame(scope = s, attribute = a, model = m, groups = nrow(f), auc_gap = max(f$auc) - min(f$auc), oe_gap = max(f$oe) - min(f$oe), tpr_gap = max(f$tpr) - min(f$tpr), fpr_gap = max(f$fpr) - min(f$fpr)))
    }
  }
}
num_cols = sapply(gaps, is.numeric)
gaps[num_cols] = round(gaps[num_cols], 4)
print(gaps, row.names = FALSE)
write.csv(gaps, file.path(tab_dir, "fairness_gaps.csv"), row.names = FALSE)


# 4. figures ----
#global xgboost over all test patients, one row per group
f = fair[fair$scope == "all" & fair$model == "global_xgb", ]
f = f[nrow(f):1, ]
labs = paste0(f$attribute, ": ", f$group, ifelse(f$small, " *", ""))
ypos = seq_len(nrow(f))

#png(file.path(fig_dir, "fairness_auc_oe.png"), width = 1200, height = 750, res = 130)
par(mfrow = c(1, 2), mar = c(4.5, 12, 3, 1))
plot(f$auc, ypos, xlim = range(c(f$auc_low, f$auc_high)), yaxt = "n", pch = 19, col = "gray25", xlab = "ROC AUC (95% interval)", ylab = "", main = "discrimination")
segments(f$auc_low, ypos, f$auc_high, ypos, col = "gray25", lwd = 2)
axis(2, at = ypos, labels = labs, las = 1, cex.axis = 0.8)
abline(v = fair$auc[fair$scope == "all" & fair$model == "global_xgb" & fair$group == "Caucasian"], lty = 3, col = "gray80")
par(mar = c(4.5, 1, 3, 1))
plot(f$oe, ypos, xlim = range(c(f$oe_low, f$oe_high, 1)), yaxt = "n", pch = 19, col = "gray25", xlab = "observed / expected readmissions (95% interval)", ylab = "", main = "calibration")
segments(f$oe_low, ypos, f$oe_high, ypos, col = "gray25", lwd = 2)
abline(v = 1, lty = 2, col = "gray50")
par(mfrow = c(1, 1), mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()

#png(file.path(fig_dir, "fairness_tpr_fpr.png"), width = 1200, height = 750, res = 130)
par(mfrow = c(1, 2), mar = c(4.5, 12, 3, 1))
plot(f$tpr, ypos, xlim = c(0, 1), yaxt = "n", pch = 19, col = "#3B5E99", xlab = "true positive rate", ylab = "", main = "readmissions found")
segments(f$tpr_low, ypos, f$tpr_high, ypos, col = "#3B5E99", lwd = 2)
axis(2, at = ypos, labels = labs, las = 1, cex.axis = 0.8)
par(mar = c(4.5, 1, 3, 1))
plot(f$fpr, ypos, xlim = c(0, 1), yaxt = "n", pch = 19, col = "gray40", xlab = "false positive rate", ylab = "", main = "false alarms")
segments(f$fpr_low, ypos, f$fpr_high, ypos, col = "gray40", lwd = 2)
par(mfrow = c(1, 1), mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()
