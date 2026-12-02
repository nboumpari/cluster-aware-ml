#02b_datasets.R
#splits model_data.rds into the two tables the analysis uses. run it after
#02_preprocessing.R. it saves into data/processed/:
#  classification_data.rds/.csv: alive patients only, for the readmission models
#  clustering_data.rds/.csv: everyone, with the clustering inputs and the columns that describe the clusters

# 0. paths and settings ----

out_dir = "data/processed"
model_data = readRDS(file.path(out_dir, "model_data.rds"))
nrow(model_data)


# 1. classification table ----
#a patient who died cant come back, so their "no" would teach the model that very
#sick and died means low risk. hospice patients stay, 16 of them came back within 30 days
class_data = model_data[model_data$died == "no", ]
class_data$died = NULL
#an empty "Died" level breaks some models
class_data = droplevels(class_data)

print(nrow(class_data))
print(table(class_data$set))
print(table(class_data$set, class_data$readmit30))
print(round(mean(class_data$readmit30 == "yes") * 100, 2))
print(levels(class_data$disp_group))

#the rds keeps the factor levels and their order, the csv is for excel
saveRDS(class_data, file.path(out_dir, "classification_data.rds"))
write.csv(class_data, file.path(out_dir, "classification_data.csv"), row.names = FALSE)


# 2. clustering table: the inputs ----
#the clustering keeps the deaths too, they say a lot about how sick people are.
#three sides of a patient: how often, how heavy the stay, diabetes control
often_cols = c("number_inpatient", "number_emergency", "number_outpatient")
heavy_cols = c("time_in_hospital", "num_lab_procedures", "num_procedures",
               "num_medications", "number_diagnoses")
clust_num = c(often_cols, heavy_cols)

clust_data = model_data

clust_data$dm_main = factor(ifelse(clust_data$diag_1_group == "Diabetes", "yes", "no"), levels = c("no", "yes"))
print(round(mean(clust_data$dm_main == "yes") * 100, 1))

clust_cat = c("insulin", "change", "diabetesMed", "A1Cresult", "dm_main",
              "dm_type1", "dm_uncontrolled", "dm_complication")


# 3. clustering table: log and scale the numbers ----
#the visit counts are mostly zeros with a long tail (skewness 5.5 to 21), so a
#patient with 40 ER visits would swamp every distance. the other five are only
#mildly skewed. mean and SD come from the train rows only (deaths included)
train_rows = clust_data$set == "train"
for (col in clust_num) {
  x = clust_data[[col]]
  if (col %in% often_cols) {
    x = log1p(x)
  }
  clust_data[[paste0(col, "_z")]] = (x - mean(x[train_rows])) / sd(x[train_rows])
}


# 4. clustering table: put it together ----
#the inputs are left out of the description on purpose. the clusters were built to
#differ on them, so comparing the clusters on the inputs would only show back what
#the algorithm did (Gao, Bien and Witten 2024)
describe_cols = c("age_mid", "age_band", "gender", "race", "payer_code", "adm_type", "src_group", "disp_group", "medical_specialty", "diag_1_group", "diag_2_group", "diag_3_group", "max_glu_serum", "readmit30", "died")
clust_keep = c("encounter_id", "set", paste0(clust_num, "_z"), clust_cat, describe_cols)
clust_data = clust_data[, clust_keep]

print(nrow(clust_data))
print(table(clust_data$set))
print(table(clust_data$set, clust_data$died))
print(length(clust_num) + length(clust_cat))  # clustering inputs
print(length(describe_cols))
print(round(colMeans(clust_data[train_rows, paste0(clust_num, "_z")]), 3))  # should all be 0

saveRDS(clust_data, file.path(out_dir, "clustering_data.rds"))
write.csv(clust_data, file.path(out_dir, "clustering_data.csv"), row.names = FALSE)

print(list.files(out_dir))
