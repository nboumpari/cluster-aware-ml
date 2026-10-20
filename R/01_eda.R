#01_eda.R
#exploratory analysis of 30 day readmission, Diabetes 130-US hospitals 1999-2008 (UCI).
#run it from the project root (open msc-thesis.Rproj). figures go to
#outputs/figures/R/eda/ and tables to outputs/tables/R/


# 0. paths and settings ----

fig_dir = "outputs/figures/R/eda"
tab_dir = "outputs/tables/R"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

#one size for every saved figure, so they all look the same in the report
fig_w = 1100
fig_h = 750
fig_res = 130

col_bar = "blue"
col_pos = "#C44E52"  #red for the readmitted class
col_ref = "gray30"  #dashed reference lines

# 1. loading the data ----
#missing values are written as "?" in this file, so they have to be read as NA.
#check.names = FALSE keeps names like "glyburide-metformin" as they are

raw = read.csv(
  file.choose(),
  header = TRUE,
  stringsAsFactors = FALSE,
  na.strings = c("?", "", "NA"),
  check.names = FALSE
)

print(nrow(raw))  # 101766 encounters
print(ncol(raw))  # 50 variables
print(length(unique(raw$patient_nbr)))  # 71518 unique patients


# 2. light cleaning: de-duplicate + drop non-readmittable encounters ----
#2a. one encounter per patient. if the same person landed in both train and test
#later, the model could "cheat". encounter_id grows over time, so after sorting the
#first row of each patient is their first visit

df = raw[order(raw$encounter_id), ]
df = df[!duplicated(df$patient_nbr), ]
n_after_dedup = nrow(df)

#2b. codes 11, 13, 14, 19, 20, 21 mean the patient died or went to hospice
expired_codes = c(11, 13, 14, 19, 20, 21)
df = df[!(df$discharge_disposition_id %in% expired_codes), ]
n_after_expired = nrow(df)


print(nrow(raw))
print(n_after_dedup)
print(nrow(raw) - n_after_dedup)  # duplicate encounters removed
print(nrow(df))
print(n_after_dedup - n_after_expired)  # encounters removed
print(nrow(df))  # Final analysis rows


# 3. build the binary target and tidy a few categorical columns for cleaner visuals ----
#the target is early readmission only, so the positive class is "<30"
df$readmit30 = ifelse(df$readmitted == "<30", 1, 0)

#otherwise R sorts the age labels alphabetically on the plots
age_levels = c("[0-10)", "[10-20)", "[20-30)", "[30-40)", "[40-50)",
               "[50-60)", "[60-70)", "[70-80)", "[80-90)", "[90-100)")
df$age = factor(df$age, levels = age_levels)

df$A1Cresult = factor(df$A1Cresult, levels = c("None", "Norm", ">7", ">8"))
df$max_glu_serum = factor(df$max_glu_serum, levels = c("None", "Norm", ">200", ">300"))

#missing race gets its own bar instead of disappearing from the plots
race_plot = df$race
race_plot[is.na(race_plot)] = "Missing"

#drawn as a reference line on the rate charts
overall_rate = mean(df$readmit30) * 100
print(sprintf("%.2f%%", overall_rate))  # Overall 30-day readmission rate


# 4. target distribution ----
three_class = table(factor(df$readmitted, levels = c("NO", ">30", "<30")))
print(three_class)
print(round(prop.table(three_class) * 100, 2))

binary_tab = table(df$readmit30)
print(binary_tab)
print(round(prop.table(binary_tab) * 100, 2))

# Figure 01: the three original classes
# png(file.path(fig_dir, "01_readmitted_three_classes.png"), width = fig_w, height = fig_h, res = fig_res)
bp = barplot(three_class,
             col = c("gray70", "gray50", col_pos),
             ylim = c(0, max(three_class) * 1.15),
             main = "Distribution of the readmitted variable (3 classes)",
             xlab = "readmitted", ylab = "Number of patients", border = "white") ; bp
text(bp, three_class, labels = three_class, pos = 3, cex = 0.9)
dev.off()

# Figure 02: the binary target we will actually model
# png(file.path(fig_dir, "02_target_binary.png"), width = fig_w, height = fig_h, res = fig_res)
bp = barplot(binary_tab,
             names.arg = c("0: not readmitted <30", "1: readmitted <30"),
             col = c("gray70", col_pos),
             ylim = c(0, max(binary_tab) * 1.15),
             main = "Binary target: early (30-day) readmission",
             ylab = "Number of patients", border = "white") ; bp
pct = round(prop.table(binary_tab) * 100, 1)
text(bp, binary_tab, labels = paste0(binary_tab, " (", pct, "%)"), pos = 3, cex = 0.9)
dev.off()


# 5. missing values ----
miss_frac = colMeans(is.na(df)) ; miss_frac
miss_pct = round(sort(miss_frac[miss_frac > 0], decreasing = TRUE) * 100, 2) ; miss_pct


print(data.frame(column = names(miss_pct), percent_missing = as.numeric(miss_pct)))

write.csv(
  data.frame(column = names(miss_pct), percent_missing = as.numeric(miss_pct)),
  file.path(tab_dir, "missingness.csv"),
  row.names = FALSE
)

# Figure 03: missing values, only the columns that have gaps
# png(file.path(fig_dir, "03_missingness.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 10, 4, 2))  #room for the long column names
miss_vals = rev(miss_pct)  #so the biggest bar is on top
bp = barplot(miss_vals,
        horiz = TRUE, las = 1,
        col = col_bar, xlim = c(0, 110),
        main = "Missing values by column (%)",
        xlab = "Percent missing", border = "white")
text(miss_vals, bp, labels = paste0(miss_vals, "%"), pos = 4, cex = 0.85)
dev.off()


# 6. demographics ----

print(table(df$age, useNA = "ifany"))
print(table(df$gender)) # there are 3 invalid gender cases
print(table(race_plot))

# Figure 04: age
# png(file.path(fig_dir, "04_age.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(7, 5, 4, 2))
age_counts = table(df$age)
bp = barplot(age_counts, col = col_bar, las = 2, border = "white",
        ylim = c(0, max(age_counts) * 1.1),
        main = "Patients by age band", ylab = "Number of patients")
text(bp, age_counts, labels = age_counts, pos = 3, cex = 0.8)
dev.off()

# Figure 05: gender
# png(file.path(fig_dir, "05_gender.png"), width = fig_w, height = fig_h, res = fig_res)
gender_counts = table(df$gender)
bp = barplot(gender_counts, col = col_bar, border = "white",
        ylim = c(0, max(gender_counts) * 1.1),
        main = "Patients by gender", ylab = "Number of patients")
text(bp, gender_counts, labels = gender_counts, pos = 3, cex = 0.9)
dev.off()

# Figure 06: race
# png(file.path(fig_dir, "06_race.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(10, 6.5, 4, 2))
race_counts = sort(table(race_plot), decreasing = TRUE)
bp = barplot(race_counts, col = col_bar, las = 2, border = "white",
        ylim = c(0, max(race_counts) * 1.1),
        main = "Patients by race")
title(ylab = "Number of patients", line = 4.5)  #otherwise the title overlaps the axis numbers
text(bp, race_counts, labels = race_counts, pos = 3, cex = 0.9)
dev.off()


# 7. numeric / utilisation columns: summaries and distributions ----
num_cols = c("time_in_hospital", "num_lab_procedures", "num_procedures",
             "num_medications", "number_outpatient", "number_emergency",
             "number_inpatient", "number_diagnoses")

print(summary(df[num_cols]))  # NUMERIC COLUMNS: summary()

num_summary = data.frame(
  variable = num_cols,
  min = NA, median = NA, mean = NA, max = NA, sd = NA
)
for (i in seq_along(num_cols)) {
  x = df[[num_cols[i]]]
  num_summary$min[i] = min(x)
  num_summary$median[i] = median(x)
  num_summary$mean[i] = round(mean(x), 2)
  num_summary$max[i] = max(x)
  num_summary$sd[i] = round(sd(x), 2)
}
write.csv(num_summary, file.path(tab_dir, "numeric_summary.csv"), row.names = FALSE)
num_summary

# Figure 07: time in hospital
# png(file.path(fig_dir, "07_time_in_hospital.png"), width = fig_w, height = fig_h, res = fig_res)
hist(df$time_in_hospital, breaks = 0:14, col = col_bar, border = "white",
     main = "Length of stay (days in hospital)",
     xlab = "time_in_hospital (days)", ylab = "Number of patients")
dev.off()

# Figure 08: number of lab procedures
# png(file.path(fig_dir, "08_num_lab_procedures.png"), width = fig_w, height = fig_h, res = fig_res)
hist(df$num_lab_procedures, breaks = 30, col = col_bar, border = "white",
     main = "Number of lab procedures",
     xlab = "num_lab_procedures", ylab = "Number of patients")
dev.off()

# Figure 09: number of medications
# png(file.path(fig_dir, "09_num_medications.png"), width = fig_w, height = fig_h, res = fig_res)
hist(df$num_medications, breaks = 30, col = col_bar, border = "white",
     main = "Number of medications",
     xlab = "num_medications", ylab = "Number of patients")
dev.off()

# Figure 10: number of diagnoses
# png(file.path(fig_dir, "10_number_diagnoses.png"), width = fig_w, height = fig_h, res = fig_res)
hist(df$number_diagnoses, breaks = 0:16, col = col_bar, border = "white",
     main = "Number of diagnoses recorded",
     xlab = "number_diagnoses", ylab = "Number of patients")
dev.off()

# Figure 11: prior visits. most patients have 0, so the x axis is capped at 10 or
#the histogram is just one tall bar
# png(file.path(fig_dir, "11_prior_visits.png"), width = fig_w, height = fig_h, res = fig_res)
par(mfrow = c(1, 3))
hist(pmin(df$number_outpatient, 10), breaks = 0:10, col = col_bar, border = "white",
     main = "Prior outpatient visits", xlab = "number_outpatient (capped at 10)")
hist(pmin(df$number_emergency, 10), breaks = 0:10, col = col_bar, border = "white",
     main = "Prior emergency visits", xlab = "number_emergency (capped at 10)")
hist(pmin(df$number_inpatient, 10), breaks = 0:10, col = col_bar, border = "white",
     main = "Prior inpatient visits", xlab = "number_inpatient (capped at 10)")
dev.off()


# 8. numeric columns vs the target (boxplots) ----
target_label = factor(df$readmit30, levels = c(0, 1),
                       labels = c("not <30", "<30"))

# Figure 12: length of stay by readmission
# png(file.path(fig_dir, "12_box_time_in_hospital.png"), width = fig_w, height = fig_h, res = fig_res)
boxplot(df$time_in_hospital ~ target_label, col = c("gray70", col_pos),
        main = "Length of stay by early readmission",
        xlab = "Readmitted within 30 days?", ylab = "time_in_hospital (days)")
dev.off()

# Figure 13: number of medications by readmission
# png(file.path(fig_dir, "13_box_num_medications.png"), width = fig_w, height = fig_h, res = fig_res)
boxplot(df$num_medications ~ target_label, col = c("gray70", col_pos),
        main = "Number of medications by early readmission",
        xlab = "Readmitted within 30 days?", ylab = "num_medications")
dev.off()

# Figure 14: prior inpatient visits by readmission
#png(file.path(fig_dir, "14_box_number_inpatient.png"), width = fig_w, height = fig_h, res = fig_res)
boxplot(df$number_inpatient ~ target_label, col = c("gray70", col_pos),
        main = "Prior inpatient visits by early readmission",
        xlab = "Readmitted within 30 days?", ylab = "number_inpatient")
dev.off()


# 9. correlation between the numeric columns ----
cor_mat = cor(df[num_cols], method = "spearman")  #spearman because the counts are skewed and full of zeros
print(round(cor_mat, 2))  # Spearman correlation between numeric columns
write.csv(round(cor_mat, 3), file.path(tab_dir, "numeric_correlation.csv"))

# Figure 15: correlation heatmap, with the value written in each cell
p = ncol(cor_mat)
z = t(cor_mat)[, p:1]  #image() draws from the bottom up, so flip to get row 1 on top
heat_cols = colorRampPalette(c("#3B4CC0", "white", "#B40426"))(100)
# png(file.path(fig_dir, "15_numeric_correlation.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(10, 10, 4, 2))
image(1:p, 1:p, z, col = heat_cols, zlim = c(-1, 1), axes = FALSE,
      xlab = "", ylab = "", main = "Spearman correlation between numeric features")
axis(1, at = 1:p, labels = colnames(cor_mat), las = 2, cex.axis = 0.8)
axis(2, at = 1:p, labels = rev(colnames(cor_mat)), las = 2, cex.axis = 0.8)
for (i in 1:p) {
  for (j in 1:p) {
    text(i, j, sprintf("%.2f", z[i, j]), cex = 0.75)
  }
}
box()
dev.off()


# 10. readmission rate by category ----
#readmit30 is 0/1, so its mean inside a group is the readmission rate of that group


rate_age = tapply(df$readmit30, df$age, mean) * 100
print(round(rate_age, 2))  # By age band
write.csv(data.frame(age = names(rate_age), readmit_pct = round(as.numeric(rate_age), 2)),
          file.path(tab_dir, "readmit_rate_by_age.csv"), row.names = FALSE)

rate_a1c = tapply(df$readmit30, df$A1Cresult, mean) * 100
print(round(rate_a1c, 2))  # By A1C result

# Figure 16: rate by age
# png(file.path(fig_dir, "16_readmit_by_age.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(7, 5, 4, 2))
bp = barplot(rate_age, col = col_bar, las = 2, ylim = c(0, max(rate_age) * 1.2),
             main = "30-day readmission rate by age band",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_age, sprintf("%.1f", rate_age), pos = 3, cex = 0.8)
legend("topleft", legend = sprintf("overall = %.1f%%", overall_rate),
       lty = 2, lwd = 2, col = col_ref, bty = "n")
dev.off()

# Figure 17: rate by A1C result
# png(file.path(fig_dir, "17_readmit_by_A1Cresult.png"), width = fig_w, height = fig_h, res = fig_res)
bp = barplot(rate_a1c, col = col_bar, ylim = c(0, max(rate_a1c) * 1.2),
             main = "30-day readmission rate by A1C result",
             xlab = "A1Cresult", ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_a1c, sprintf("%.1f", rate_a1c), pos = 3, cex = 0.8)
dev.off()

# Figure 18: rate by admission type. Newborn (n=9) and Trauma Center (n=18) are tiny
#and codes 5, 6, 8 mean "not recorded", so codes 4 to 8 share one bar. a rate from
#a handful of patients would just be noise
adm_labels = c("1" = "Emergency", "2" = "Urgent", "3" = "Elective",
               "4" = "Other / Unknown", "5" = "Other / Unknown", "6" = "Other / Unknown",
               "7" = "Other / Unknown", "8" = "Other / Unknown")
df$adm_type = adm_labels[as.character(df$admission_type_id)]
rate_adm = sort(tapply(df$readmit30, df$adm_type, mean) * 100, decreasing = TRUE)
print(round(rate_adm, 2))  # By admission type

# png(file.path(fig_dir, "18_readmit_by_admission_type.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(9, 5, 4, 2))
bp = barplot(rate_adm, col = col_bar, las = 2, ylim = c(0, max(rate_adm) * 1.2),
             main = "30-day readmission rate by admission type",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_adm, sprintf("%.1f", rate_adm), pos = 3, cex = 0.8)
dev.off()

# Figure 19: rate by prior inpatient visits, grouped as 0, 1, 2, 3+ because few
#patients have more
inpat_group = ifelse(df$number_inpatient >= 3, "3+", as.character(df$number_inpatient))
inpat_group = factor(inpat_group, levels = c("0", "1", "2", "3+"))
rate_inpat = tapply(df$readmit30, inpat_group, mean) * 100
print(round(rate_inpat, 2))  # By prior inpatient visits

#png(file.path(fig_dir, "19_readmit_by_prior_inpatient.png"), width = fig_w, height = fig_h, res = fig_res)
bp = barplot(rate_inpat, col = col_bar, ylim = c(0, max(rate_inpat) * 1.2),
             main = "30-day readmission rate by prior inpatient visits",
             xlab = "number_inpatient (grouped)", ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_inpat, sprintf("%.1f", rate_inpat), pos = 3, cex = 0.8)
dev.off()


# 11. primary diagnosis (diag_1): group ICD-9 codes into clinical categories ----
#the ranges are the usual groups for this dataset (Strack et al. 2014). V and E codes
#become NA as numbers, so they end up as "Other"
d = suppressWarnings(as.numeric(df$diag_1))
diag_group = rep("Other", nrow(df))
diag_group[!is.na(d) & d >= 390 & d <= 459] = "Circulatory"
diag_group[!is.na(d) & d == 785] = "Circulatory"
diag_group[!is.na(d) & d >= 460 & d <= 519] = "Respiratory"
diag_group[!is.na(d) & d == 786] = "Respiratory"
diag_group[!is.na(d) & d >= 520 & d <= 579] = "Digestive"
diag_group[!is.na(d) & d == 787] = "Digestive"
diag_group[!is.na(d) & floor(d) == 250] = "Diabetes"
diag_group[!is.na(d) & d >= 800 & d <= 999] = "Injury"
diag_group[!is.na(d) & d >= 710 & d <= 739] = "Musculoskeletal"
diag_group[!is.na(d) & d >= 580 & d <= 629] = "Genitourinary"
diag_group[!is.na(d) & d == 788] = "Genitourinary"
diag_group[!is.na(d) & d >= 140 & d <= 239] = "Neoplasms"
df$diag_group = diag_group


grp_counts = sort(table(df$diag_group), decreasing = TRUE)
print(grp_counts)  # Counts

rate_grp = tapply(df$readmit30, df$diag_group, mean) * 100
rate_grp = rate_grp[order(rate_grp, decreasing = TRUE)]
print(round(rate_grp, 2))  # Readmission rate by diagnosis group
write.csv(
  data.frame(diagnosis_group = names(rate_grp),
             count = as.numeric(grp_counts[names(rate_grp)]),
             readmit_pct = round(as.numeric(rate_grp), 2)),
  file.path(tab_dir, "readmit_rate_by_diagnosis_group.csv"), row.names = FALSE
)

# Figure 20: how common each primary diagnosis group is
#png(file.path(fig_dir, "20_diagnosis_group_counts.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(9, 5, 4, 2))
barplot(grp_counts, col = col_bar, las = 2, border = "white",
        main = "Primary diagnosis group (diag_1)", ylab = "Number of patients")
dev.off()

# Figure 21: readmission rate by primary diagnosis group
#png(file.path(fig_dir, "21_readmit_by_diagnosis_group.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(9, 5, 4, 2))
bp = barplot(rate_grp, col = col_bar, las = 2, ylim = c(0, max(rate_grp) * 1.2),
             main = "30-day readmission rate by primary diagnosis group",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_grp, sprintf("%.1f", rate_grp), pos = 3, cex = 0.8)
dev.off()


# 12. secondary diagnoses (diag_2, diag_3): rates and group mix ----
#diag_1 is the main reason for the stay, diag_2 and diag_3 are other conditions the
#patient has. same grouping as above, for all three, so a condition can be compared
#as a main vs a secondary diagnosis

diag_cols = c("diag_1", "diag_2", "diag_3")
group_levels = c("Circulatory", "Respiratory", "Digestive", "Diabetes",
                 "Injury", "Musculoskeletal", "Genitourinary", "Neoplasms",
                 "Other", "Missing")

#% of encounters in each group, one column per diagnosis
group_share = matrix(0, nrow = length(group_levels), ncol = length(diag_cols),
                     dimnames = list(group_levels, diag_cols))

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
  df[[paste0(col, "_group")]] = g
  counts = table(factor(g, levels = group_levels))
  group_share[, col] = as.numeric(counts) / nrow(df) * 100
}

# Figure 22: readmission rate by secondary diagnosis group (diag_2)
rate_grp2 = tapply(df$readmit30, df$diag_2_group, mean) * 100
rate_grp2 = rate_grp2[order(rate_grp2, decreasing = TRUE)]
print(round(rate_grp2, 2))  # Readmission rate by diag_2 group
# png(file.path(fig_dir, "22_readmit_by_diag2_group.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(10, 5, 4, 2))
bp = barplot(rate_grp2, col = col_bar, las = 2, ylim = c(0, max(rate_grp2) * 1.2),
             main = "30-day readmission rate by secondary diagnosis group (diag_2)",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_grp2, sprintf("%.1f", rate_grp2), pos = 3, cex = 0.8)
dev.off()

# Figure 23: readmission rate by additional diagnosis group (diag_3)
rate_grp3 = tapply(df$readmit30, df$diag_3_group, mean) * 100
rate_grp3 = rate_grp3[order(rate_grp3, decreasing = TRUE)]
print(round(rate_grp3, 2))  # Readmission rate by diag_3 group
# png(file.path(fig_dir, "23_readmit_by_diag3_group.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(10, 5, 4, 2))
bp = barplot(rate_grp3, col = col_bar, las = 2, ylim = c(0, max(rate_grp3) * 1.2),
             main = "30-day readmission rate by additional diagnosis group (diag_3)",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_grp3, sprintf("%.1f", rate_grp3), pos = 3, cex = 0.8)
dev.off()

#sorted by how common each group is as the main diagnosis, easier to read
group_share = group_share[order(group_share[, "diag_1"], decreasing = TRUE), ]

print(round(group_share, 1))  # Diagnosis-group mix (% of encounters)

# Figure 24: diag_1, diag_2 and diag_3 side by side
bar_cols = c("darkturquoise", "orange", "gray60")
# png(file.path(fig_dir, "24_diagnosis_groups_diag123.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(10, 5, 4, 2))
barplot(t(group_share), beside = TRUE, border = "white", col = bar_cols, las = 2,
        ylab = "Percent of encounters",
        main = "Diagnosis-group mix: primary (diag_1) vs secondary (diag_2, diag_3)")
legend("topright", legend = c("diag_1 (primary)", "diag_2", "diag_3"),
       fill = bar_cols, border = NA, bty = "n")
dev.off()


# 13. medication overview ----
#each drug column is "No", "Steady", "Up" or "Down". anything other than "No" means
#the drug was given
med_cols = c("metformin", "repaglinide", "nateglinide", "chlorpropamide",
             "glimepiride", "acetohexamide", "glipizide", "glyburide",
             "tolbutamide", "pioglitazone", "rosiglitazone", "acarbose",
             "miglitol", "troglitazone", "tolazamide", "examide", "citoglipton",
             "insulin", "glyburide-metformin", "glipizide-metformin",
             "glimepiride-pioglitazone", "metformin-rosiglitazone",
             "metformin-pioglitazone")

med_usage = numeric(length(med_cols))
names(med_usage) = med_cols
for (m in med_cols) {
  med_usage[m] = mean(df[[m]] != "No") * 100
}
med_usage = sort(med_usage, decreasing = TRUE)
print(round(med_usage, 2))  # medication usage (%)

# Figure 25: medication usage
#png(file.path(fig_dir, "25_medication_usage.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 11, 4, 2))
barplot(rev(med_usage), horiz = TRUE, las = 1, col = col_bar,
        main = "How often each medication is prescribed (%)",
        xlab = "Percent of patients", border = "white")
dev.off()


# 14. demographics vs the outcome ----
#figures 4 to 6 showed the counts. this checks whether the readmission rate differs
#by race and gender, which matters for the fairness part later

# Figure 26: readmission rate by race
rate_race = sort(tapply(df$readmit30, race_plot, mean) * 100, decreasing = TRUE)
print(round(rate_race, 2))  # Readmission rate by race
# png(file.path(fig_dir, "26_readmit_by_race.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(10, 5, 4, 2))
bp = barplot(rate_race, col = col_bar, las = 2, ylim = c(0, max(rate_race) * 1.2),
             main = "30-day readmission rate by race",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_race, sprintf("%.1f", rate_race), pos = 3, cex = 0.8)
legend("topright", legend = sprintf("overall = %.1f%%", overall_rate),
       lty = 2, lwd = 2, col = col_ref, bty = "n")
dev.off()

# Figure 27: readmission rate by gender, without the 3 "Unknown/Invalid" rows
gender_keep = df$gender %in% c("Female", "Male")
rate_gender = tapply(df$readmit30[gender_keep], df$gender[gender_keep], mean) * 100
print(round(rate_gender, 2))  # Readmission rate by gender
# png(file.path(fig_dir, "27_readmit_by_gender.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 5, 4, 2))
bp = barplot(rate_gender, col = col_bar, ylim = c(0, max(rate_gender) * 1.2),
             main = "30-day readmission rate by gender",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_gender, sprintf("%.1f", rate_gender), pos = 3, cex = 0.8)
legend("topright", legend = sprintf("overall = %.1f%%", overall_rate),
       lty = 2, lwd = 2, col = col_ref, bty = "n")
dev.off()


# 15. discharge disposition and admission source vs the outcome ----
#where a patient goes after discharge and how they came in are known to be strong
#signals. the raw fields are id codes, so they are grouped first (IDS_mapping.csv
#has the meaning of each code)

disp = df$discharge_disposition_id
disp_group = rep("Other / Unknown", nrow(df))
disp_group[disp == 1] = "Home"
disp_group[disp %in% c(6, 8)] = "Home + home health"
disp_group[disp %in% c(3, 4, 5, 15, 22, 23, 24)] = "SNF / other facility"
disp_group[disp %in% c(2, 9, 10)] = "Another hospital"
disp_group[disp == 7] = "Left AMA"
df$disp_group = disp_group
rate_disp = sort(tapply(df$readmit30, df$disp_group, mean) * 100, decreasing = TRUE)
print(round(rate_disp, 2))  # Readmission rate by discharge disposition

# Figure 28: readmission rate by discharge disposition (horizontal for the long labels)
# png(file.path(fig_dir, "28_readmit_by_discharge.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 11, 4, 2))
bp = barplot(rev(rate_disp), horiz = TRUE, las = 1, col = col_bar, border = "white",
             xlim = c(0, max(rate_disp) * 1.15),
             main = "30-day readmission rate by discharge disposition",
             xlab = "Readmission rate (%)")
abline(v = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(rev(rate_disp), bp, sprintf("%.1f", rev(rate_disp)), pos = 4, cex = 0.8)
dev.off()

src = df$admission_source_id
src_group = rep("Other / Unknown", nrow(df))
src_group[src == 7] = "Emergency room"
src_group[src == 1] = "Physician referral"
src_group[src %in% c(2, 3)] = "Clinic / HMO referral"
src_group[src %in% c(4, 5, 6, 10, 18, 22, 25, 26)] = "Transfer from facility"
df$src_group = src_group
rate_src = sort(tapply(df$readmit30, df$src_group, mean) * 100, decreasing = TRUE)
print(round(rate_src, 2))  # Readmission rate by admission source

# Figure 29: readmission rate by admission source
# png(file.path(fig_dir, "29_readmit_by_admission_source.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 11, 4, 2))
bp = barplot(rev(rate_src), horiz = TRUE, las = 1, col = col_bar, border = "white",
             xlim = c(0, max(rate_src) * 1.15),
             main = "30-day readmission rate by admission source",
             xlab = "Readmission rate (%)")
abline(v = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(rev(rate_src), bp, sprintf("%.1f", rev(rate_src)), pos = 4, cex = 0.8)
dev.off()


# 16. utilisation counts vs the outcome ----
#the bars stay in their natural order so the trend is easy to see

# Figure 30: rate by prior emergency visits (0, 1, 2, 3+)
emer_group = ifelse(df$number_emergency >= 3, "3+", as.character(df$number_emergency))
emer_group = factor(emer_group, levels = c("0", "1", "2", "3+"))
rate_emer = tapply(df$readmit30, emer_group, mean) * 100
print(round(rate_emer, 2))  # Readmission rate by prior emergency visits
# png(file.path(fig_dir, "30_readmit_by_prior_emergency.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 5, 4, 2))
bp = barplot(rate_emer, col = col_bar, ylim = c(0, max(rate_emer) * 1.2),
             main = "30-day readmission rate by prior emergency visits",
             xlab = "number_emergency (grouped)", ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_emer, sprintf("%.1f", rate_emer), pos = 3, cex = 0.8)
dev.off()

# Figure 31: rate by prior outpatient visits (0, 1, 2, 3+)
out_group = ifelse(df$number_outpatient >= 3, "3+", as.character(df$number_outpatient))
out_group = factor(out_group, levels = c("0", "1", "2", "3+"))
rate_out = tapply(df$readmit30, out_group, mean) * 100
print(round(rate_out, 2))  # Readmission rate by prior outpatient visits
# png(file.path(fig_dir, "31_readmit_by_prior_outpatient.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 5, 4, 2))
bp = barplot(rate_out, col = col_bar, ylim = c(0, max(rate_out) * 1.2),
             main = "30-day readmission rate by prior outpatient visits",
             xlab = "number_outpatient (grouped)", ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_out, sprintf("%.1f", rate_out), pos = 3, cex = 0.8)
dev.off()

# Figure 32: rate by number of diagnoses (binned)
nd_group = cut(df$number_diagnoses, breaks = c(0, 4, 5, 6, 7, 8, 9, 16),
               labels = c("1-4", "5", "6", "7", "8", "9", "10-16"))
rate_nd = tapply(df$readmit30, nd_group, mean) * 100
print(round(rate_nd, 2))  # Readmission rate by number of diagnoses
# png(file.path(fig_dir, "32_readmit_by_number_diagnoses.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 5, 4, 2))
bp = barplot(rate_nd, col = col_bar, ylim = c(0, max(rate_nd) * 1.2),
             main = "30-day readmission rate by number of diagnoses",
             xlab = "number_diagnoses (grouped)", ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_nd, sprintf("%.1f", rate_nd), pos = 3, cex = 0.8)
dev.off()


# 17. medication decisions vs the outcome ----
#everyone here has diabetes, so it's worth seeing whether a diabetes drug was given,
#whether the regimen changed and what happened with insulin

# Figure 33: rate by whether the medication regimen changed
rate_change = tapply(df$readmit30, df$change, mean) * 100
print(round(rate_change, 2))  # Readmission rate by medication change
# png(file.path(fig_dir, "33_readmit_by_change.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 5, 4, 2))
bp = barplot(rate_change, col = col_bar, ylim = c(0, max(rate_change) * 1.2),
             names.arg = c("Ch (changed)", "No (no change)"),
             main = "30-day readmission rate by medication change",
             ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_change, sprintf("%.1f", rate_change), pos = 3, cex = 0.8)
dev.off()

# Figure 34: rate by whether any diabetes medication was prescribed
rate_dmed = tapply(df$readmit30, df$diabetesMed, mean) * 100
print(round(rate_dmed, 2))  # Readmission rate by diabetesMed
# png(file.path(fig_dir, "34_readmit_by_diabetesMed.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 5, 4, 2))
bp = barplot(rate_dmed, col = col_bar, ylim = c(0, max(rate_dmed) * 1.2),
             names.arg = c("No", "Yes"),
             main = "30-day readmission rate by diabetes medication",
             xlab = "diabetesMed", ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_dmed, sprintf("%.1f", rate_dmed), pos = 3, cex = 0.8)
dev.off()

# Figure 35: rate by insulin handling
ins = factor(df$insulin, levels = c("No", "Down", "Steady", "Up"))
rate_ins = tapply(df$readmit30, ins, mean) * 100
print(round(rate_ins, 2))  # Readmission rate by insulin
# png(file.path(fig_dir, "35_readmit_by_insulin.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 5, 4, 2))
bp = barplot(rate_ins, col = col_bar, ylim = c(0, max(rate_ins) * 1.2),
             main = "30-day readmission rate by insulin handling",
             xlab = "insulin", ylab = "Readmission rate (%)", border = "white")
abline(h = overall_rate, lty = 2, lwd = 2, col = col_ref)
text(bp, rate_ins, sprintf("%.1f", rate_ins), pos = 3, cex = 0.8)
dev.off()


# 18. encounters per patient (raw data) ----
#this uses the raw file on purpose, to show why section 2 keeps only the first
#visit: many patients were admitted more than once
enc_per_patient = as.integer(table(raw$patient_nbr))
enc_capped = ifelse(enc_per_patient >= 6, "6+", as.character(enc_per_patient))
enc_capped = factor(enc_capped, levels = c("1", "2", "3", "4", "5", "6+"))
enc_dist = table(enc_capped)
print(enc_dist)  # Encounters per patient (raw)
print(length(enc_per_patient))  # Patients
print(nrow(raw))  # Encounters
# png(file.path(fig_dir, "36_encounters_per_patient.png"), width = fig_w, height = fig_h, res = fig_res)
par(mar = c(5, 6, 4, 2))
bp = barplot(enc_dist, col = col_bar, ylim = c(0, max(enc_dist) * 1.1),
             main = "Encounters per patient (raw data, before de-duplication)",
             xlab = "Number of encounters", ylab = "Number of patients", border = "white")
text(bp, enc_dist, labels = enc_dist, pos = 3, cex = 0.8)
dev.off()


# 19. univariate signal strength ranking (Cramer's V) ----
#how strongly is each feature linked to readmission on its own? Cramer's V puts
#every feature on the same 0 to 1 scale. with a two level target it is just
#sqrt(chi-squared / N). numbers are cut into bands first so they are compared the
#same way as the categories. it looks at one feature at a time and ignores overlap
#between them, so it is only a hint, the models have the final word

y = df$readmit30

#unique() around the quartile cuts is needed because skewed columns with lots of
#zeros give repeated cut points, and cut() refuses those

feat = list()
feat[["prior inpatient visits"]] = ifelse(df$number_inpatient >= 3, "3+", as.character(df$number_inpatient))
feat[["prior emergency visits"]] = ifelse(df$number_emergency >= 3, "3+", as.character(df$number_emergency))
feat[["prior outpatient visits"]] = ifelse(df$number_outpatient >= 3, "3+", as.character(df$number_outpatient))
feat[["number of diagnoses"]] = cut(df$number_diagnoses, c(0, 4, 5, 6, 7, 8, 9, 16))
feat[["discharge disposition"]] = df$disp_group
feat[["admission source"]] = df$src_group
feat[["admission type"]] = df$adm_type
feat[["age band"]] = df$age
feat[["race"]] = race_plot
feat[["gender"]] = ifelse(df$gender %in% c("Female", "Male"), df$gender, NA)
feat[["diag_1 group"]] = df$diag_1_group
feat[["diag_2 group"]] = df$diag_2_group
feat[["diag_3 group"]] = df$diag_3_group
feat[["A1C result"]] = df$A1Cresult
feat[["max glucose serum"]] = df$max_glu_serum
feat[["diabetes medication"]] = df$diabetesMed
feat[["medication change"]] = df$change
feat[["insulin"]] = df$insulin
feat[["time in hospital"]] = cut(df$time_in_hospital, unique(quantile(df$time_in_hospital, seq(0, 1, 0.25))), include.lowest = TRUE)
feat[["num medications"]] = cut(df$num_medications, unique(quantile(df$num_medications, seq(0, 1, 0.25))), include.lowest = TRUE)
feat[["num lab procedures"]] = cut(df$num_lab_procedures, unique(quantile(df$num_lab_procedures, seq(0, 1, 0.25))), include.lowest = TRUE)
feat[["num procedures"]] = cut(df$num_procedures, unique(quantile(df$num_procedures, seq(0, 1, 0.25))), include.lowest = TRUE)

cv = numeric(length(feat))
names(cv) = names(feat)
for (nm in names(feat)) {
  tab = table(feat[[nm]], y)  #table() leaves out the NA rows
  chi = suppressWarnings(chisq.test(tab)$statistic)
  cv[nm] = sqrt(as.numeric(chi) / sum(tab))
}
cv = sort(cv, decreasing = TRUE)
print(round(cv, 3))  # Univariate signal strength (Cramer's V), strongest first

write.csv(data.frame(feature = names(cv), cramers_v = round(as.numeric(cv), 4)),
          file.path(tab_dir, "signal_strength_ranking.csv"), row.names = FALSE)

# Figure 37: the ranking, strongest on top. taller canvas because of the many bars
# png(file.path(fig_dir, "37_signal_strength_ranking.png"), width = fig_w, height = 1000, res = fig_res)
par(mar = c(5, 13, 4, 2))
bp = barplot(rev(cv), horiz = TRUE, las = 1, col = col_bar, border = "white",
             xlim = c(0, max(cv) * 1.18), cex.names = 0.85,
             main = "Univariate signal strength for 30-day readmission (Cramer's V)",
             xlab = "Cramer's V  (0 = no association, higher = stronger)")
text(rev(cv), bp, sprintf("%.3f", rev(cv)), pos = 4, cex = 0.7)
dev.off()


# 20. readmission rate by age band x primary diagnosis group ----
#every rate chart so far looked at one feature. crossing two can show patterns that
#only hold in some groups, which a single global model can miss. cells with fewer
#than 50 patients stay blank because their rate would be too shaky

age_lv = levels(df$age)
grp_lv = c("Circulatory", "Respiratory", "Digestive", "Diabetes", "Injury",
           "Musculoskeletal", "Genitourinary", "Neoplasms", "Other")
rate_mat = matrix(NA_real_, nrow = length(age_lv), ncol = length(grp_lv),
                  dimnames = list(age_lv, grp_lv))
for (a in age_lv) {
  for (g in grp_lv) {
    sel = df$age == a & df$diag_1_group == g
    if (sum(sel) >= 50) rate_mat[a, g] = mean(df$readmit30[sel]) * 100
  }
}
print(round(rate_mat, 1))  # Readmission rate (%) by age x primary diagnosis (cells with n >= 50)

heat_pal = colorRampPalette(c("#FFFFCC", "#FD8D3C", "#800026"))(100)
zr = range(rate_mat, na.rm = TRUE)
na_n = length(age_lv); ng = length(grp_lv)
z = t(rate_mat)[, na_n:1]  #flip so the youngest band is on top
# png(file.path(fig_dir, "38_rate_heatmap_age_diagnosis.png"), width = fig_w, height = fig_h, res = fig_res)
layout(matrix(c(1, 2), nrow = 1), widths = c(6, 1))
par(mar = c(9, 7, 4, 1))
image(1:ng, 1:na_n, z, col = heat_pal, zlim = zr, axes = FALSE, xlab = "", ylab = "",
      main = "30-day readmission rate (%): age band x primary diagnosis")
axis(1, at = 1:ng, labels = grp_lv, las = 2, cex.axis = 0.8)
axis(2, at = 1:na_n, labels = rev(age_lv), las = 1, cex.axis = 0.8)
for (i in 1:ng) {
  for (j in 1:na_n) {
    if (!is.na(z[i, j])) text(i, j, sprintf("%.0f", z[i, j]), cex = 0.7)
  }
}
box()
par(mar = c(9, 1, 4, 3))  #colour bar
lb = seq(zr[1], zr[2], length.out = 100)
image(1, lb, matrix(lb, nrow = 1), col = heat_pal, axes = FALSE, xlab = "", ylab = "")
axis(4, las = 1, cex.axis = 0.8); mtext("rate %", side = 3, cex = 0.7, line = 0.5); box()
layout(1)
dev.off()


# 21. feature association matrix (Cramer's V, clustered) ----
#features that measure the same thing would count twice in a distance based
#clustering, so it helps to spot them before choosing the clustering variables.
#same banded features as section 19, Cramer's V for every pair, ordered by
#hierarchical clustering so related features sit next to each other
fn = names(feat)
K = length(fn)
A = matrix(1, K, K, dimnames = list(fn, fn))
for (i in 1:(K - 1)) {
  for (j in (i + 1):K) {
    tab = table(feat[[i]], feat[[j]])
    chi = suppressWarnings(chisq.test(tab)$statistic)
    mind = min(nrow(tab), ncol(tab)) - 1
    v = if (mind > 0) sqrt(as.numeric(chi) / (sum(tab) * mind)) else 0
    A[i, j] = v; A[j, i] = v
  }
}
ord = hclust(as.dist(1 - A))$order
A = A[ord, ord]
print(K)  # Feature association matrix built (K x K), clustered order

assoc_pal = colorRampPalette(c("#FFFFFF", "#41B6C4", "#0C2C84"))(100)
zA = t(A)[, K:1]
# png(file.path(fig_dir, "39_feature_association_matrix.png"), width = fig_w, height = fig_h, res = fig_res)
layout(matrix(c(1, 2), nrow = 1), widths = c(6, 1))
par(mar = c(11, 11, 4, 1))
image(1:K, 1:K, zA, col = assoc_pal, zlim = c(0, 1), axes = FALSE, xlab = "", ylab = "",
      main = "Feature association matrix (Cramer's V, clustered)")
axis(1, at = 1:K, labels = rownames(A), las = 2, cex.axis = 0.6)
axis(2, at = 1:K, labels = rev(rownames(A)), las = 1, cex.axis = 0.6)
box()
par(mar = c(11, 1, 4, 3))
lb = seq(0, 1, length.out = 100)
image(1, lb, matrix(lb, nrow = 1), col = assoc_pal, axes = FALSE, xlab = "", ylab = "")
axis(4, las = 1, cex.axis = 0.8); mtext("V", side = 3, cex = 0.7, line = 0.5); box()
layout(1)
dev.off()


# 22. PCA of the numeric features, coloured by readmission ----
#a first look at whether patients form groups on the numbers, and whether the
#readmitted sit anywhere different. scale. = TRUE because the columns have very
#different ranges. ~70k points would be one blob as a scatter, so it is drawn as a
#density. if the two panels look the same, the numbers alone cant separate the classes
pr = prcomp(df[num_cols], scale. = TRUE)
ve = round(100 * (pr$sdev^2) / sum(pr$sdev^2), 1)
print(ve[1:5])  # PCA variance explained, first 5 PCs (%)
print(round(pr$rotation[, 1], 2))  # PC1 loadings
print(round(pr$rotation[, 2], 2))  # PC2 loadings
print(round(cor(df[num_cols], pr$x[, 1:2]), 2))  # Correlation of each feature with PC1 and PC2
sc = pr$x[, 1:2]
xl = range(sc[, 1]); yl = range(sc[, 2])
dens_ramp = colorRampPalette(c("white", "darkturquoise", "#08306B"))
# png(file.path(fig_dir, "40_pca_by_readmission.png"), width = fig_w, height = fig_h, res = fig_res)
par(mfrow = c(1, 2), mar = c(5, 5, 4, 2))
smoothScatter(sc[df$readmit30 == 0, ], xlim = xl, ylim = yl, colramp = dens_ramp,
              xlab = sprintf("PC1 (%.1f%%)", ve[1]), ylab = sprintf("PC2 (%.1f%%)", ve[2]),
              main = "Not readmitted")
smoothScatter(sc[df$readmit30 == 1, ], xlim = xl, ylim = yl, colramp = dens_ramp,
              xlab = sprintf("PC1 (%.1f%%)", ve[1]), ylab = sprintf("PC2 (%.1f%%)", ve[2]),
              main = "Readmitted (< 30 days)")
par(mfrow = c(1, 1))
dev.off()


# 23. table 1: features by outcome ----
#the usual first table of a medical study. numbers get mean (SD) per outcome and the
#standardized mean difference, so the gap is on the same scale for every feature.
#categories get the size and readmission rate of every level
y0 = df$readmit30 == 0
y1 = df$readmit30 == 1

#numeric part
tab1_num = data.frame(variable = num_cols, not_readmitted = "", readmitted = "",
                      SMD = NA_real_, stringsAsFactors = FALSE)
for (i in seq_along(num_cols)) {
  x = df[[num_cols[i]]]
  m0 = mean(x[y0]); s0 = sd(x[y0]); m1 = mean(x[y1]); s1 = sd(x[y1])
  sp = sqrt(((sum(y0) - 1) * s0^2 + (sum(y1) - 1) * s1^2) / (sum(y0) + sum(y1) - 2))
  tab1_num$not_readmitted[i] = sprintf("%.1f (%.1f)", m0, s0)
  tab1_num$readmitted[i] = sprintf("%.1f (%.1f)", m1, s1)
  tab1_num$SMD[i] = round((m1 - m0) / sp, 3)
}
print(tab1_num)  # Table 1 - numeric features (mean (SD) by outcome, with SMD)
write.csv(tab1_num, file.path(tab_dir, "table1_numeric.csv"), row.names = FALSE)

#categorical part
cat_list = list("age band" = as.character(df$age), "race" = race_plot,
                "gender" = df$gender, "discharge disposition" = df$disp_group,
                "admission source" = df$src_group, "A1C result" = as.character(df$A1Cresult),
                "diabetes medication" = df$diabetesMed, "medication change" = df$change,
                "insulin" = df$insulin, "primary diagnosis" = df$diag_1_group)
cat_rows = data.frame(feature = character(), level = character(), n = integer(),
                      pct_of_cohort = numeric(), readmit_rate = numeric(),
                      stringsAsFactors = FALSE)
for (nm in names(cat_list)) {
  v = cat_list[[nm]]
  for (lv in sort(unique(v[!is.na(v)]))) {
    sel = !is.na(v) & v == lv
    cat_rows = rbind(cat_rows, data.frame(
      feature = nm, level = lv, n = sum(sel),
      pct_of_cohort = round(100 * sum(sel) / nrow(df), 1),
      readmit_rate = round(100 * mean(df$readmit30[sel]), 1),
      stringsAsFactors = FALSE))
  }
}
print(cat_rows)  # Table 1 - categorical features (n, % of cohort, readmission rate)
write.csv(cat_rows, file.path(tab_dir, "table1_categorical.csv"), row.names = FALSE)


# 24. feature profile heatmap: how each diagnosis group differs from average ----
#every numeric column becomes a z-score, then gets averaged inside each primary
#diagnosis group. red means the group is above average on that feature, blue below.
#this is the same kind of profile the clusters will get later
prof_groups = c("Circulatory", "Respiratory", "Digestive", "Diabetes", "Injury",
                "Musculoskeletal", "Genitourinary", "Neoplasms", "Other")
Z = scale(df[num_cols])
prof = matrix(NA_real_, nrow = length(num_cols), ncol = length(prof_groups),
              dimnames = list(num_cols, prof_groups))
for (g in prof_groups) {
  sel = df$diag_1_group == g
  prof[, g] = colMeans(Z[sel, , drop = FALSE])
}
print(round(prof, 2))  # Feature profile (mean z-score) by primary diagnosis group

prof_pal = colorRampPalette(c("#2166AC", "#F7F7F7", "#B2182B"))(100)
zmax = max(abs(prof)); zr = c(-zmax, zmax)  #symmetric so white sits exactly at 0
nf = length(num_cols); nprg = length(prof_groups)
zp = t(prof)[, nf:1]  #flip so the first feature is on top
# png(file.path(fig_dir, "41_feature_profile_by_diagnosis.png"), width = fig_w, height = fig_h, res = fig_res)
layout(matrix(c(1, 2), nrow = 1), widths = c(6, 1))
par(mar = c(9, 10, 4, 1))
image(1:nprg, 1:nf, zp, col = prof_pal, zlim = zr, axes = FALSE, xlab = "", ylab = "",
      main = "Feature profile by primary diagnosis group (mean z-score)")
axis(1, at = 1:nprg, labels = prof_groups, las = 2, cex.axis = 0.8)
axis(2, at = 1:nf, labels = rev(num_cols), las = 1, cex.axis = 0.8)
for (i in 1:nprg) {
  for (j in 1:nf) {
    text(i, j, sprintf("%+.2f", zp[i, j]), cex = 0.7)
  }
}
box()
par(mar = c(9, 1, 4, 3))  #colour bar
lb = seq(zr[1], zr[2], length.out = 100)
image(1, lb, matrix(lb, nrow = 1), col = prof_pal, axes = FALSE, xlab = "", ylab = "")
axis(4, las = 1, cex.axis = 0.8); mtext("z", side = 3, cex = 0.7, line = 0.5); box()
layout(1)
dev.off()
