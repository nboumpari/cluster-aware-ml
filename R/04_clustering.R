#04_clustering.R
#RQ2: groups patients by how big a health problem they have, using 16 inputs (how
#often they use the hospital, how heavy the stay is, diabetes control). the clusters
#are described afterwards only with the other columns. fitted on train only
#
#section 2 checks the inputs, sections 3 and 4 fit k-prototypes, section 5 draws the
#silhouette plots


# 0. packages, paths and settings ----
library(ClustOfVar)
library(clustMixType)
library(cluster)  #silhouette
library(mclust)  #adjusted rand index

fig_dir = "outputs/figures/R/clustering"
tab_dir = "outputs/tables/R"
mod_dir = "outputs/models"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(mod_dir, recursive = TRUE, showWarnings = FALSE)

SEED = 222  


# 1. load the clustering table ----
#pick data/processed/clustering_data.rds
cd = readRDS(file.choose())
print(dim(cd))

num_inputs = c("number_inpatient_z", "number_emergency_z", "number_outpatient_z",
               "time_in_hospital_z", "num_lab_procedures_z", "num_procedures_z",
               "num_medications_z", "number_diagnoses_z")
cat_inputs = c("insulin", "change", "diabetesMed", "A1Cresult", "dm_main",
               "dm_type1", "dm_uncontrolled", "dm_complication")

train = cd[cd$set == "train", ]
print(nrow(train))


# 2. do the inputs repeat each other? ----
#if two inputs say almost the same thing, it counts twice in the distances. this is
#only a check, no input is dropped automatically
tree = hclustvar(X.quanti = as.matrix(train[, num_inputs]), X.quali = train[, cat_inputs])
print(round(tree$height, 3))

#png(file.path(fig_dir, "input_dendrogram.png"), width = 1000, height = 750, res = 130)
par(mar = c(1, 4.5, 3, 1))
plot(tree, main = "how the 16 clustering inputs group together", sub = "")
rect.hclust(tree, k = 4, border = "#4C72B0")
par(mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()

#three groups, one per side the inputs were picked for. squared loading = how
#strongly an input is tied to its group, 0 to 1
groups3 = cutreevar(tree, k = 3)
print(groups3$cluster)
for (g in 1:3) {
  print(round(groups3$var[[g]], 3))
}

#lets see also with 4 cuts
groups4 = cutreevar(tree, k = 4)
print(groups4$cluster)
for (g in 1:4) {
  print(round(groups4$var[[g]], 3))
}
# now the cuts make more sense: 
# how often: the 3 visit counts
# how heavy: the 5 stay measures, plus A1C, which barely belongs (0.04)
# diabetes treatment: insulin, change, diabetesMed (0.66–0.73)
# coded diabetes: the 4 dm_ columns


#the closest pairs in the tree, measured directly with cramer's v
close_pairs = list(c("dm_main", "dm_complication"), c("insulin", "change"), c("insulin", "diabetesMed"), c("change", "diabetesMed"))
for (pp in close_pairs) {
  tb = table(train[[pp[1]]], train[[pp[2]]])
  chi = suppressWarnings(chisq.test(tb, correct = FALSE)$statistic)
  print(round(as.numeric(sqrt(chi / (sum(tb) * (min(dim(tb)) - 1)))), 3))
  print(tb)
}

# we can see from crammer's v that dm_main and complication 0.66, 
# insulin and change 0.62, insulin and diabetesMed 0.58, 
# change and diabetesMed 0.51. These are kind of close, but no pair repeats the 
# other, so we decided to keep all 16 variables in the clustering

#bootstrap stability of the groups, for 2 to 15 groups
# this refits the tree on 50 bootstrap samples and checks whether the same groups come back
set.seed(SEED)
#png(file.path(fig_dir, "input_stability.png"), width = 900, height = 700, res = 130)
stab = stability(tree, B = 50)
#dev.off()
print(round(stab$meanCR, 3))
# the result of this is that for the 4 groups we saw earlier, the agreement is 0.996, 
# so the groups are very stable
# the two groups seem like a nice option but the 2 groups it refers to are 
# the top split of the dendrogram we printed earlier, so:
#group 1: the 4 dm_ columns (dm_main, dm_complication, dm_type1, dm_uncontrolled)
#group 2: everything else: visit counts, stay measures, A1C, insulin, change, diabetesMed
#it's stable (0.995) because the coded diagnosis columns are very different from the rest, 
# so they always split off first. But it puts visits, the weight of the stay and treatment 
# into one group, which says little about the inputs. 4 groups seems to be the most natural choice
# considering the kind of variables we have..


# 3. k-prototypes (since we have mixed data) for 2 to 8 clusters ----
#distance = squared euclidean on the scaled numbers + lambda per categorical
#mismatch. lambda puts the two kinds of input on a similar footing
x = train[, c(num_inputs, cat_inputs)]
lambda = lambdaest(x)
print(round(lambda, 3))

#alive patients only, since those are what the per cluster models learn from. used
#to check cluster sizes, never to build the clusters
readm = train$readmit30 == "yes" & train$died == "no"

#k-prototypes can end somewhere else from each random start, so each k gets 5 starts
#and the lowest cost is kept. the ARI of the starts with the kept one shows stability
ks = 2:8
n_starts = 5
fits = list()
k_table = data.frame(k = ks, cost = NA, start_agreement = NA, smallest = NA, min_readmissions = NA, silhouette = NA)
for (i in seq_along(ks)) {
  runs = list()
  costs = c()
  for (s in 1:n_starts) {
    set.seed(SEED + s)
    runs[[s]] = kproto(x, k = ks[i], lambda = lambda, nstart = 1, keep.data = FALSE, verbose = FALSE)
    costs = c(costs, runs[[s]]$tot.withinss)
  }
  best_run = runs[[which.min(costs)]]
  fits[[i]] = best_run
  ari = c()
  for (s in 1:n_starts) {
    ari = c(ari, adjustedRandIndex(runs[[s]]$cluster, best_run$cluster))
  }
  k_table$cost[i] = min(costs)
  k_table$start_agreement[i] = mean(ari)
  k_table$smallest[i] = min(best_run$size)
  k_table$min_readmissions[i] = min(tapply(readm, best_run$cluster, sum))} # the run will take some time

#silhouette needs every pair of patients, too big for 57,211, so a random 5,000 with
#the same distance k-prototypes uses
set.seed(SEED)
sil_idx = sample(nrow(x), 5000)
xs = x[sil_idx, ]
d_sil = as.matrix(dist(xs[, num_inputs]))^2
for (v in cat_inputs) {
  d_sil = d_sil + lambda * outer(as.character(xs[[v]]), as.character(xs[[v]]), "!=")
}
for (i in seq_along(ks)) {
  sil = silhouette(fits[[i]]$cluster[sil_idx], as.dist(d_sil))
  k_table$silhouette[i] = mean(sil[, "sil_width"])
}

k_table$cost = round(k_table$cost)
k_table[, c("start_agreement", "silhouette")] = round(k_table[, c("start_agreement", "silhouette")], 3)
print(k_table, row.names = FALSE)
write.csv(k_table, file.path(tab_dir, "kproto_choose_k.csv"), row.names = FALSE)

for (i in seq_along(ks)) {
  print(fits[[i]]$size)
}

#png(file.path(fig_dir, "kproto_elbow.png"), width = 900, height = 700, res = 130)
plot(ks, k_table$cost, type = "b", pch = 19, col = "gray25", xlab = "number of clusters (k)", ylab = "total within cluster cost", main = "k-prototypes: elbow")
#dev.off()

#png(file.path(fig_dir, "kproto_silhouette.png"), width = 900, height = 700, res = 130)
plot(ks, k_table$silhouette, type = "b", pch = 19, col = "gray25", xlab = "number of clusters (k)", ylab = "average silhouette width", main = "k-prototypes: silhouette (5,000 patients)")
#dev.off()

saveRDS(list(fits = fits, ks = ks, lambda = lambda, sil_idx = sil_idx), file.path(mod_dir, "rq2_kproto_fits.rds"))


# 4. the chosen k, from 30 starts ----
#k = 4 has the highest silhouette, the elbow bends there, and its smallest cluster
#still holds 480 readmissions
k_final = 4

#the 5 starts often disagreed, so 30 starts. if the lowest cost keeps coming back
#it can be trusted
n_final = 30
final_runs = list()
final_costs = c()
for (s in 1:n_final) {
  set.seed(SEED + s)
  final_runs[[s]] = kproto(x, k = k_final, lambda = lambda, nstart = 1, keep.data = FALSE, verbose = FALSE)
  final_costs = c(final_costs, final_runs[[s]]$tot.withinss)
}
km = final_runs[[which.min(final_costs)]]
print(round(sort(final_costs)))

final_ari = c()
for (s in 1:n_final) {
  final_ari = c(final_ari, adjustedRandIndex(final_runs[[s]]$cluster, km$cluster))
}
print(round(sort(final_ari, decreasing = TRUE), 3))
print(sum(final_ari > 0.95))  # starts that found the best solution
print(round(adjustedRandIndex(km$cluster, fits[[which(ks == k_final)]]$cluster), 3))  # best of 30 vs best of 5

print(km$size)
print(tapply(readm, km$cluster, sum))
print(round(mean(silhouette(km$cluster[sil_idx], as.dist(d_sil))[, "sil_width"]), 3))

#the centers are for assigning test patients, not for describing the clusters
print(km$centers)

saveRDS(list(km = km, k_final = k_final, lambda = lambda, costs = final_costs, ari = final_ari), file.path(mod_dir, "rq2_kproto_final.rds"))


# 5. silhouette plots, 2 to 4 clusters ----
#silhouette needs at least 2 clusters. same 5,000 patients and distance as section 3
sil_cols = c("#3B5E99", "#8FA9D1", "gray35", "gray70")  #same cluster colours as the description plots

#png(file.path(fig_dir, "silhouette_kproto.png"), width = 1500, height = 650, res = 130)
par(mfrow = c(1, 3))
for (k in 2:4) {
  sil = silhouette(fits[[which(ks == k)]]$cluster[sil_idx], as.dist(d_sil))
  print(round(mean(sil[, "sil_width"] < 0) * 100, 1))  # % of patients closer to another cluster
  plot(sil, border = NA, col = sil_cols[1:k], main = paste("k-prototypes, k =", k))
}
par(mfrow = c(1, 1))
#dev.off()

# 6. put the test patients in a cluster ----
#each test patient goes to the nearest of the 4 centers, with the same distance and
#lambda. nothing is refitted on them
test = cd[cd$set == "test", ]
cluster_test = predict(km, test[, c(num_inputs, cat_inputs)])$cluster
print(table(cluster_test))
print(round(prop.table(table(cluster_test)) * 100, 1))
print(round(prop.table(table(km$cluster)) * 100, 1))  # train, should look alike
print(tapply(test$readmit30 == "yes" & test$died == "no", cluster_test, sum))

#one row per patient, read by the per cluster models later
clusters = data.frame(encounter_id = c(train$encounter_id, test$encounter_id), set = c(rep("train", nrow(train)), rep("test", nrow(test))), cluster = c(km$cluster, cluster_test))
saveRDS(clusters, file.path(mod_dir, "rq2_kproto_clusters.rds"))

# 7. describe the clusters ----
#only with columns that did not build the clusters. training patients, since the
#clusters were built on them
cl = km$cluster
alive = train$died == "no"

print(round(tapply(train$age_mid, cl, mean), 1))  # mean age
print(round(mean(train$age_mid), 1))
print(round(tapply(train$gender == "Female", cl, mean) * 100, 1))  # % female
print(round(tapply(train$readmit30[alive] == "yes", cl[alive], mean) * 100, 1))  # % readmitted, alive patients
print(round(mean(train$readmit30[alive] == "yes") * 100, 1))
print(round(tapply(train$died == "yes", cl, mean) * 100, 1))  # % died
print(round(mean(train$died == "yes") * 100, 1))

#share of each category per cluster, next to the share in all training patients.
#gap = the biggest distance of any cluster from everyone, in percentage points
describe_cat = c("gender", "race", "payer_code", "adm_type", "src_group", "disp_group", "medical_specialty", "diag_1_group", "diag_2_group", "diag_3_group", "max_glu_serum")
profile = data.frame()
for (v in describe_cat) {
  tb = prop.table(table(train[[v]], cl), 2) * 100
  everyone = prop.table(table(train[[v]])) * 100
  p = as.data.frame.matrix(round(tb, 1))
  names(p) = paste0("cluster_", names(p))
  profile = rbind(profile, data.frame(variable = v, level = rownames(tb), all = round(as.numeric(everyone), 1), p, gap = round(apply(abs(tb - as.numeric(everyone)), 1, max), 1), row.names = NULL))
}
write.csv(profile, file.path(tab_dir, "cluster_profiles.csv"), row.names = FALSE)
print(head(profile[order(-profile$gap), ], 25), row.names = FALSE)  # categories that differ most between clusters

#the test patients should show the same readmission pattern, the per cluster models
#are scored on them
test_alive = test$died == "no"
print(round(tapply(test$readmit30[test_alive] == "yes", cluster_test[test_alive], mean) * 100, 1))

#same palette as the stacked bars below
clust_cols = c("#3B5E99", "#8FA9D1", "gray35", "gray70")

#png(file.path(fig_dir, "cluster_readmission.png"), width = 1000, height = 650, res = 130)
par(mfrow = c(1, 2))
readm_rate = tapply(train$readmit30[alive] == "yes", cl[alive], mean) * 100
b = barplot(readm_rate, col = "gray25", border = "white", ylim = c(0, max(readm_rate) * 1.25), xlab = "cluster", ylab = "% readmitted within 30 days", main = "readmission (alive patients)")
text(b, readm_rate, round(readm_rate, 1), pos = 3, cex = 0.85)
abline(h = mean(train$readmit30[alive] == "yes") * 100, lty = 2, col = "gray40")
death_rate = tapply(train$died == "yes", cl, mean) * 100
b = barplot(death_rate, col = "gray25", border = "white", ylim = c(0, max(death_rate) * 1.25), xlab = "cluster", ylab = "% died in hospital", main = "deaths")
text(b, death_rate, round(death_rate, 1), pos = 3, cex = 0.85)
abline(h = mean(train$died == "yes") * 100, lty = 2, col = "gray40")
par(mfrow = c(1, 1))
#dev.off()

#png(file.path(fig_dir, "cluster_age.png"), width = 900, height = 700, res = 130)
boxplot(train$age_mid ~ cl, col = clust_cols, border = "gray30", xlab = "cluster", ylab = "age (midpoint of the 10 year band)", main = "age by cluster")
#dev.off()

#stacked bars, one per categorical description variable
for (v in describe_cat) {
  tb = prop.table(table(train[[v]], cl), 2) * 100
  #png(file.path(fig_dir, paste0("cluster_", v, ".png")), width = 1000, height = 750, res = 130)
  par(mar = c(5, 4, 4, 11), xpd = TRUE)
  barplot(tb, col = colorRampPalette(c("#2B4570", "#8FA9D1", "gray90", "gray55", "gray25"))(nrow(tb)), border = "white", xlab = "cluster", ylab = "% of patients", main = paste(v, "by cluster"))
  legend("topright", inset = c(-0.36, 0), rev(rownames(tb)), fill = rev(colorRampPalette(c("#2B4570", "#8FA9D1", "gray90", "gray55", "gray25"))(nrow(tb))), bty = "n", cex = 0.7)
  par(mar = c(5.1, 4.1, 4.1, 2.1), xpd = FALSE)
  #dev.off()
}
