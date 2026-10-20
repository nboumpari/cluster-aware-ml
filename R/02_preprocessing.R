#02_preprocessing.R
#turns the raw hospital csv into the table the models use. run it after 01_eda.R.
#it saves model_data.rds (keeps the factor types), model_data.csv (same table as
#plain text) and scaling_params.csv into data/processed/


# 0. paths and settings ----

out_dir = "data/processed"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

SEED = 222  #so the split is the same every time
train_frac = 0.80

# 1. load the raw data ----
#missing values are written as "?" in this file, so they have to be read as NA
raw = read.csv(file.choose(), header = TRUE, stringsAsFactors = FALSE,
               na.strings = c("?", "", "NA"), check.names = FALSE)
nrow(raw)
ncol(raw)


# 2. clean the rows we keep ----
#i keep only the first visit of each patient. otherwise the same person can end up
#in both train and test, and the model would recognize them instead of learning.
#01b_patient_history.R also shows the readmitted label mostly says whether a later
#visit exists, which is one more reason for one row per person.
#the 3 rows with a broken gender value are too few to matter, so they go.
#
#patients who died or went to hospice stay in the table, because they say a lot
#about how sick people are and the clustering needs that. the died tag in section 3
#lets the classification drop the deaths later
df = raw[order(raw$encounter_id), ]  #encounter_id grows over time, so the first row is the first visit
df = df[!duplicated(df$patient_nbr), ]
df = df[df$gender %in% c("Female", "Male"), ]
nrow(df) # patient encounters after cleaning


# 3. build the thing we're predicting ----
#only the early comebacks count, so <30 is "yes" and both >30 and NO are "no".
#the 0/1 version is handy for the split later on
readmit_int = ifelse(df$readmitted == "<30", 1, 0)
df$readmit30 = factor(ifelse(readmit_int == 1, "yes", "no"), levels = c("no", "yes"))

#a patient who died can never come back, so their "no" means nothing. this tag is
#not a feature, it only tells the later scripts who to leave out of the classification
died_flag = df$discharge_disposition_id %in% c(11, 19, 20, 21)
df$died = factor(ifelse(died_flag, "yes", "no"), levels = c("no", "yes"))
print(sum(died_flag))  # patients who died
print(sum(df$discharge_disposition_id %in% c(13, 14)))  # patients sent to hospice


# 4. turn the raw columns into features we can use ----

#4a. age comes as bands like [70-80). the midpoint turns it into one number, so the
#model can read it as higher = older
age_mid_lookup = c("[0-10)" = 5, "[10-20)" = 15, "[20-30)" = 25, "[30-40)" = 35,
                   "[40-50)" = 45, "[50-60)" = 55, "[60-70)" = 65, "[70-80)" = 75,
                   "[80-90)" = 85, "[90-100)" = 95)
df$age_mid = as.numeric(age_mid_lookup[df$age])

#the raw bands are kept too, but only for a sensitivity check (does refitting on the
#bands change the age_mid results?). they are left out of the feature lists in
#section 6 so they never reach a model
age_levels = c("[0-10)", "[10-20)", "[20-30)", "[30-40)", "[40-50)",
               "[50-60)", "[60-70)", "[70-80)", "[80-90)", "[90-100)")
df$age_band = factor(df$age, levels = age_levels, ordered = TRUE)

#4b. admission type. Newborn and Trauma are tiny and codes 5, 6, 8 mean "not
#recorded", so they all go into Other/Unknown. a group of a handful of people
#would only give noisy numbers
adm_lookup = c("1" = "Emergency", "2" = "Urgent", "3" = "Elective",
               "4" = "Other/Unknown", "5" = "Other/Unknown", "6" = "Other/Unknown",
               "7" = "Other/Unknown", "8" = "Other/Unknown")
df$adm_type = factor(adm_lookup[as.character(df$admission_type_id)])

#4c. discharge disposition has a long list of codes, so everyone starts as
#Other/Unknown and only the codes i recognize get overwritten
disp = df$discharge_disposition_id
dg = rep("Other/Unknown", nrow(df))
dg[disp == 1] = "Home"
dg[disp %in% c(6, 8)] = "Home+HomeHealth"
dg[disp %in% c(3, 4, 5, 15, 22, 23, 24)] = "SNF/Facility"
dg[disp %in% c(2, 9, 10)] = "AnotherHospital"
dg[disp == 7] = "AMA"  #left against medical advice
dg[disp %in% c(13, 14)] = "Hospice"
dg[disp %in% c(11, 19, 20, 21)] = "Died"
df$disp_group = factor(dg)
#once the deaths are dropped "Died" is an empty level, so the modelling scripts
#need droplevels() or the models trip over it

#4d. admission source. codes 18, 25 and 26 look like blanks but are real transfer
#types, so they go under Transfer. the actual blanks fall through to Other/Unknown
src = df$admission_source_id
sg = rep("Other/Unknown", nrow(df))
sg[src == 7] = "EmergencyRoom"
sg[src == 1] = "PhysicianReferral"
sg[src %in% c(2, 3)] = "Clinic/HMO"
sg[src %in% c(4, 5, 6, 10, 18, 22, 25, 26)] = "Transfer"
df$src_group = factor(sg)

#4e. there are thousands of ICD-9 codes, way too specific to use as they are, so
#each one is rolled up into a broad family with the usual ranges for this dataset
#(Strack et al. 2014). V and E codes turn into NA as numbers, so they end up as Other
diag_cols = c("diag_1", "diag_2", "diag_3")
for (col in diag_cols) {
  d = suppressWarnings(as.numeric(df[[col]]))
  g = rep("Other", nrow(df))
  g[!is.na(d) & d >= 390 & d <= 459] = "Circulatory"
  g[!is.na(d) & d == 785] = "Circulatory"
  g[!is.na(d) & d >= 460 & d <= 519] = "Respiratory"
  g[!is.na(d) & d == 786] = "Respiratory"
  g[!is.na(d) & d >= 520 & d <= 579] = "Digestive"
  g[!is.na(d) & d == 787] = "Digestive"
  g[!is.na(d) & floor(d) == 250] = "Diabetes"
  g[!is.na(d) & d >= 800 & d <= 999] = "Injury"
  g[!is.na(d) & d >= 710 & d <= 739] = "Musculoskeletal"
  g[!is.na(d) & d >= 580 & d <= 629] = "Genitourinary"
  g[!is.na(d) & d == 788] = "Genitourinary"
  g[!is.na(d) & d >= 140 & d <= 239] = "Neoplasms"
  g[is.na(df[[col]])] = "Missing"  #the original "?" values
  df[[paste0(col, "_group")]] = factor(g)
}

#4e2. the broad groups lose the detail inside a diabetes code. in 250.xy:
#  x is the complication (0 none, 1 ketoacidosis, 2 hyperosmolar, 3 coma,
#  4 kidney, 5 eyes, 6 nerves, 7 circulation, 8 other, 9 unspecified)
#  y is type and control (0 type 2, 1 type 1, 2 type 2 uncontrolled,
#  3 type 1 uncontrolled)
#01b_patient_history.R shows the patients who come back most often have far more
#type 1, uncontrolled and complicated diabetes, so these become three yes/no
#columns. codes without the extra digits ("250", "250.1") cant show the type, so
#they count as "no"
dm_type1 = rep(FALSE, nrow(df))
dm_uncontrolled = rep(FALSE, nrow(df))
dm_complication = rep(FALSE, nrow(df))
for (col in diag_cols) {
  x = df[[col]]
  x[is.na(x)] = ""
  is_dm = substr(x, 1, 3) == "250"
  digit4 = substr(x, 5, 5)  #"250.83" gives "8"
  digit5 = substr(x, 6, 6)  #"250.83" gives "3"
  dm_type1 = dm_type1 | (is_dm & digit5 %in% c("1", "3"))
  dm_uncontrolled = dm_uncontrolled | (is_dm & digit5 %in% c("2", "3"))
  dm_complication = dm_complication | (is_dm & digit4 %in% c("1", "2", "3", "4", "5", "6", "7", "8", "9"))
}
df$dm_type1 = factor(ifelse(dm_type1, "yes", "no"), levels = c("no", "yes"))
df$dm_uncontrolled = factor(ifelse(dm_uncontrolled, "yes", "no"), levels = c("no", "yes"))
df$dm_complication = factor(ifelse(dm_complication, "yes", "no"), levels = c("no", "yes"))
print(round(mean(dm_type1) * 100, 1))  # % of patients with type 1 diabetes coded
print(round(mean(dm_uncontrolled) * 100, 1))  # % with uncontrolled diabetes coded
print(round(mean(dm_complication) * 100, 1))  # % with a diabetes complication coded

#4f. the lab results go from not measured up to high, so the levels are set in that order
df$A1Cresult = factor(df$A1Cresult, levels = c("None", "Norm", ">7", ">8"))
df$max_glu_serum = factor(df$max_glu_serum, levels = c("None", "Norm", ">200", ">300"))

#4g. a missing race gets its own "Missing" level. "not recorded" can mean something
#here, and there is no imputation anywhere in this script
race = df$race; race[is.na(race)] = "Missing"
df$race = factor(race)

#4h. medical_specialty and payer_code are nearly half blank and have lots of rare
#values. a specialty with three patients cant teach the model anything, so the
#blanks become "Unknown", the most common values stay and the rest become "Other"
ms = df$medical_specialty; ms[is.na(ms)] = "Unknown"
ms_top = names(sort(table(ms), decreasing = TRUE))[1:10]
ms[!(ms %in% ms_top)] = "Other"
df$medical_specialty = factor(ms)

pc = df$payer_code; pc[is.na(pc)] = "Unknown"
pc_top = names(sort(table(pc), decreasing = TRUE))[1:8]
pc[!(pc %in% pc_top)] = "Other"
df$payer_code = factor(pc)

#4i. these are already clean categories
df$gender = factor(df$gender)
df$change = factor(df$change)
df$diabetesMed = factor(df$diabetesMed)


# 5. keep the meds that actually vary ----
#most of the 23 drug columns are "No" for nearly everyone. a column that is the same
#for everybody tells the model nothing, so a drug stays only if at least 1% of
#patients took it. this removes columns, not patients
med_cols = c("metformin", "repaglinide", "nateglinide", "chlorpropamide",
             "glimepiride", "acetohexamide", "glipizide", "glyburide",
             "tolbutamide", "pioglitazone", "rosiglitazone", "acarbose",
             "miglitol", "troglitazone", "tolazamide", "examide", "citoglipton",
             "insulin", "glyburide-metformin", "glipizide-metformin",
             "glimepiride-pioglitazone", "metformin-rosiglitazone",
             "metformin-pioglitazone")
med_keep = c()
med_drop = c()
for (m in med_cols) {
  used = mean(df[[m]] != "No") * 100
  if (used >= 1){med_keep = c(med_keep, m)}
  else {med_drop = c(med_drop, m)}
}
for (m in med_keep) df[[m]] = factor(df[[m]])
print(med_keep)
print(med_drop)


# 6. put the final table together ----
numeric_features = c("age_mid", "time_in_hospital", "num_lab_procedures",
                     "num_procedures", "num_medications", "number_outpatient",
                     "number_emergency", "number_inpatient", "number_diagnoses")
factor_features = c("race", "gender", "adm_type", "disp_group", "src_group",
                    "medical_specialty", "payer_code",
                    "diag_1_group", "diag_2_group", "diag_3_group",
                    "dm_type1", "dm_uncontrolled", "dm_complication",
                    "A1Cresult", "max_glu_serum", "change", "diabetesMed", med_keep)

#encounter_id, age_band and died ride along in the saved table but are not in the
#feature lists, so they never end up in a model
keep_cols = c("encounter_id", numeric_features, factor_features, "age_band", "died", "readmit30")
model_data = df[, keep_cols]


# 7. split into train and test, but keep the class balance ----
#one row per patient, so splitting rows is the same as splitting patients. the
#80/20 draw happens separately for readmitted, not readmitted and died, so both
#sets get the same ~9% readmission rate and the same share of deaths
strata = ifelse(died_flag, "died", ifelse(readmit_int == 1, "yes", "no"))
set.seed(SEED)
is_train = rep(FALSE, nrow(model_data))
for (cl in c("no", "yes", "died")) {
  idx = which(strata == cl)
  train_idx = sample(idx, round(train_frac * length(idx)))
  is_train[train_idx] = TRUE
}
model_data$set = ifelse(is_train, "train", "test")


# 8. work out how to scale the numbers, using train rows only ----
#the test set has to stay unseen, so the mean and SD come from the training rows
#only. the died patients are left out too, since these numbers are for the
#classification models and those never see them. the saved table stays unscaled.
#(the clustering logs the counts first, so it works out its own scaling)
train_rows = model_data$set == "train" & model_data$died == "no"
scaling_params = data.frame(feature = numeric_features, train_mean = NA, train_sd = NA)
for (i in seq_along(numeric_features)) {
  x = model_data[[numeric_features[i]]][train_rows]
  scaling_params$train_mean[i] = mean(x)
  scaling_params$train_sd[i] = sd(x)
}
#to scale later: z = (x - train_mean) / train_sd, on both train and test


# 9. save all and print a quick summary ----
saveRDS(model_data, file.path(out_dir, "model_data.rds"))
write.csv(model_data, file.path(out_dir, "model_data.csv"), row.names = FALSE)
write.csv(scaling_params, file.path(out_dir, "scaling_params.csv"), row.names = FALSE)

print(nrow(model_data))
print(length(numeric_features) + length(factor_features))
print(length(numeric_features))
print(length(factor_features))
print(levels(model_data$age_band))

split_tab = table(model_data$set)
print(split_tab)

#without the died patients, since that's what the classification sees. both
#splits should sit near the ~9% overall rate
alive = model_data$died == "no"
print(round(prop.table(table(model_data$set[alive], model_data$readmit30[alive]), 1) * 100, 2))
print(table(model_data$set, model_data$died))  # died patients in train and test
print(table(model_data$set[alive]))  # rows the classification will use, per split

print(round(cbind(mean = scaling_params$train_mean, sd = scaling_params$train_sd), 2))

str(model_data)

print(list.files(out_dir))
