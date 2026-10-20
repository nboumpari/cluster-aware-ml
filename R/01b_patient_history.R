#01b_patient_history.R
#follows the five patients with the most visits over time, to see which variables
#make frequent visitors stand out. those are candidates for the clustering. it also
#checks what repeat visits do to the readmitted label, which decides whether to keep
#only the first visit per patient.
#
#works on the raw file (all 101,766 visits) and doesnt write any data.
#the data has no dates, so visits are ordered by encounter_id, assuming a bigger id
#means a later visit. section 5 checks that this holds up


# 0. paths and settings ----
#the png() and dev.off() lines are commented out, so the plots only show on screen.
#to save them, uncomment those lines and run from the project root
fig_dir = "outputs/figures/R/patient_history"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)


# 1. load the raw data ----
d = read.csv(file.choose(), header = TRUE, stringsAsFactors = FALSE, na.strings = c("?", "", "NA"))
print(nrow(d))  # visits in the raw file
print(length(unique(d$patient_nbr)))  # different patients

#"None" means the test wasnt done, which is information, so it must not become NA
d$A1Cresult[is.na(d$A1Cresult)] = "None"
d$max_glu_serum[is.na(d$max_glu_serum)] = "None"


# 2. put every patient's visits in order ----
#k is the visit number for the patient, n their total visits, last marks their final visit
d = d[order(d$patient_nbr, d$encounter_id), ]
d$k = ave(d$encounter_id, d$patient_nbr, FUN = seq_along)
n_visits = table(d$patient_nbr)
d$n = as.numeric(n_visits[as.character(d$patient_nbr)])

#a visit is the last one when the next row belongs to someone else
same_next = c(d$patient_nbr[-1] == d$patient_nbr[-nrow(d)], FALSE)
d$last = !same_next

#the inpatient count of the next visit, to check in section 5 whether it goes up
#after a readmission
d$next_inpatient = c(d$number_inpatient[-1], NA)
d$next_inpatient[d$last] = NA

#same ICD-9 grouping as 02_preprocessing.R, only for diag_1
code_num = suppressWarnings(as.numeric(d$diag_1))
g = rep("Other", nrow(d))
g[!is.na(code_num) & code_num >= 390 & code_num <= 459] = "Circulatory"
g[!is.na(code_num) & code_num == 785] = "Circulatory"
g[!is.na(code_num) & code_num >= 460 & code_num <= 519] = "Respiratory"
g[!is.na(code_num) & code_num == 786] = "Respiratory"
g[!is.na(code_num) & code_num >= 520 & code_num <= 579] = "Digestive"
g[!is.na(code_num) & code_num == 787] = "Digestive"
g[!is.na(code_num) & floor(code_num) == 250] = "Diabetes"
g[!is.na(code_num) & code_num >= 800 & code_num <= 999] = "Injury"
g[!is.na(code_num) & code_num >= 710 & code_num <= 739] = "Musculoskeletal"
g[!is.na(code_num) & code_num >= 580 & code_num <= 629] = "Genitourinary"
g[!is.na(code_num) & code_num == 788] = "Genitourinary"
g[!is.na(code_num) & code_num >= 140 & code_num <= 239] = "Neoplasms"
g[is.na(d$diag_1)] = "Missing"
d$diag_1_group = g

#yes/no columns so sections 6 and 7 can compare patients. the mean of a TRUE/FALSE
#column is the share of TRUE
age_mid_lookup = c("[0-10)" = 5, "[10-20)" = 15, "[20-30)" = 25, "[30-40)" = 35, "[40-50)" = 45, "[50-60)" = 55, "[60-70)" = 65, "[70-80)" = 75, "[80-90)" = 85, "[90-100)" = 95)
d$age_mid = as.numeric(age_mid_lookup[d$age])
d$diag_diabetes = d$diag_1_group == "Diabetes"
d$a1c_tested = d$A1Cresult != "None"
d$a1c_high = d$A1Cresult == ">8"
d$glu_tested = d$max_glu_serum != "None"
d$insulin_used = d$insulin != "No"
d$med_change = d$change == "Ch"
d$diabetes_med = d$diabetesMed == "Yes"
d$came_via_er = d$admission_source_id == 7
d$emergency_type = d$admission_type_id == 1
d$home_discharge = d$discharge_disposition_id == 1
d$female = d$gender == "Female"
d$african_american = d$race %in% "AfricanAmerican"  #%in% so a missing race gives FALSE instead of NA
d$medicare = d$payer_code %in% "MC"
d$medicaid = d$payer_code %in% "MD"
d$payer_missing = is.na(d$payer_code)

#first visit of each patient, the same starting point as the main pipeline
f = d[d$k == 1, ]


# 3. how many times does each patient show up? ----
#77% of patients come once, but the 16,773 who come back bring 47,021 visits,
#close to half of all rows. the busiest patient has 40
visit_groups = cut(as.numeric(n_visits), c(0, 1, 2, 3, 5, 10, 100), labels = c("1", "2", "3", "4 to 5", "6 to 10", "11+"))
print(table(visit_groups))  # patients by number of visits
print(max(n_visits))  # most visits by one patient
print(sum(n_visits >= 2))  # patients with 2 or more visits
print(sum(n_visits[n_visits >= 2]))  # visits that belong to those patients

#png(file.path(fig_dir, "visits_per_patient.png"), width = 1000, height = 650, res = 130)
vt = table(visit_groups)
b = barplot(vt, col = "darkturquoise", border = "white", ylim = c(0, max(vt) * 1.15), xlab = "visits in the data", ylab = "patients")
text(b, vt, vt, pos = 3)
#dev.off()


# 4. the label mostly says "is there another visit later?" ----
#if the label was only about the patient, it wouldnt care whether the data holds a
#later visit. it does: a <30 visit is followed by another visit 71.6% of the time,
#>30 60.8%, NO only 0.9%
next_share = tapply(!d$last, d$readmitted, mean)
print(round(next_share, 3))  # share followed by another visit, by label

#the other way round, an earlier visit is almost never NO (1.6%). for anyone with
#several visits, only the last one can really be NO
print(round(prop.table(table(d$readmitted[!d$last])), 3))  # labels of visits that have a later visit
print(round(prop.table(table(d$readmitted[d$last & d$n >= 2])), 3))  # labels of the last visit, patients with 2+ visits

#the <30 on last visits (6.3%) are comebacks that didnt make it into the data, which
#only keeps diabetic stays of 1 to 14 days with labs and medication

#at the first visit, one time patients are readmitted early 4.0% of the time and
#the ones who come back 24% to 30%. the label already "knows" who returns
f_groups = cut(f$n, c(0, 1, 2, 3, 5, 10, 100), labels = c("1", "2", "3", "4 to 5", "6 to 10", "11+"))
print(round(tapply(f$readmitted == "<30", f_groups, mean), 3))  # <30 rate at the first visit, by total visits

#png(file.path(fig_dir, "label_vs_next_visit.png"), width = 900, height = 650, res = 130)
ns = next_share * 100
b = barplot(ns, col = c("red", "orange", "gray60"), border = "white", ylim = c(0, 110), xlab = "readmitted label of the visit", ylab = "% followed by another visit in the data")
text(b, ns, round(ns, 1), pos = 3)
#dev.off()


# 5. what changes as the visits pile up ----
#the early readmission rate climbs from 8.8% at the first visit to about 30% from
#the sixth on, and prior inpatient visits from 0.18 to 4.82
visit_number = cut(d$k, c(0, 1, 2, 3, 4, 5, 100), labels = c("1", "2", "3", "4", "5", "6+"))
r30 = tapply(d$readmitted == "<30", visit_number, mean) * 100
inp = tapply(d$number_inpatient, visit_number, mean)
print(round(r30, 1))  # % readmitted <30 days, by visit number
print(round(inp, 2))  # mean prior year inpatient visits, by visit number

#check on the visit order: if a <30 visit really comes right before the next one,
#the next visit should count one more prior stay. it does in 94% of cases (68%
#after >30), so ordering by encounter_id looks safe. it also means the prior counts
#partly count stays that are already rows in the data
has_next = !d$last
went_up = d$next_inpatient[has_next] > d$number_inpatient[has_next]
print(round(tapply(went_up, d$readmitted[has_next], mean), 3))  # share where inpatient count goes up at the next visit

#png(file.path(fig_dir, "readmit_by_visit_number.png"), width = 1000, height = 650, res = 130)
b = barplot(r30, col = "darkturquoise", border = "white", ylim = c(0, max(r30) * 1.2), xlab = "visit number for the patient", ylab = "% readmitted <30 days")
text(b, r30, round(r30, 1), pos = 3)
#dev.off()

#png(file.path(fig_dir, "inpatient_by_visit_number.png"), width = 1000, height = 650, res = 130)
b = barplot(inp, col = "darkturquoise", border = "white", ylim = c(0, max(inp) * 1.2), xlab = "visit number for the patient", ylab = "mean prior year inpatient visits")
text(b, inp, round(inp, 2), pos = 3)
#dev.off()


# 6. the five patients with the most visits, followed over time ----
#40, 28, 23, 23 and 23 visits. the next one has 22, so there is no tie
top5 = f$patient_nbr[order(-f$n, f$patient_nbr)][1:5]
print(top5)  # the five patients
print(f$n[match(top5, f$patient_nbr)])  # their number of visits

#the first three digits of a code are enough to see the condition (250 diabetes,
#572 liver, 577 pancreas)
show_cols = c("k", "age", "admission_source_id", "time_in_hospital", "num_lab_procedures", "num_medications", "number_diagnoses", "number_inpatient", "number_emergency", "number_outpatient", "diag_1", "A1Cresult", "insulin", "change", "readmitted")
for (p in top5) {
  s = d[d$patient_nbr == p, ]
  print(paste(p, s$gender[1], s$race[1], s$age[1], s$payer_code[1]))  # who this is, at the first visit
  print(s[, show_cols], row.names = FALSE)  # their visits
  print(sort(table(substr(s$diag_1, 1, 3)), decreasing = TRUE))  # main diagnosis codes, most common first
}

#three of them come back again and again for their diabetes itself, two for another
#chronic illness (liver, pancreas). what they share: young for this data, arriving
#through the ER, and mostly on insulin. section 7 checks that against everyone else

#one figure per patient, all panels against visit number. the dots on the first
#panel are the label of each visit, and the dashed lines are the average first
#visit in the whole data. only the inpatient count moves in one direction, because
#it counts the visits already in the data. the stay variables jump around the
#average, so these patients are not heavier per stay, they just come back more
rcol = c("<30" = "red", ">30" = "orange", "NO" = "gray50")
flag_cols = c("diag_diabetes", "a1c_tested", "a1c_high", "insulin_used", "med_change", "came_via_er")
flag_names = c("main diag diabetes", "A1C tested", "A1C above 8", "insulin used", "medication change", "came via ER")
for (i in 1:length(top5)) {
  s = d[d$patient_nbr == top5[i], ]
  #png(file.path(fig_dir, paste0("top_patient_", i, "_", top5[i], ".png")), width = 1600, height = 1250, res = 130)
  par(mfrow = c(3, 2), oma = c(0, 0, 2.5, 0))

  #prior year visits and the label
  par(mar = c(4, 4.5, 2.5, 1))
  m = rbind(s$number_inpatient, s$number_emergency, s$number_outpatient)
  top = max(colSums(m), 1)
  bp = barplot(m, col = c("darkturquoise", "plum", "gray80"), border = "white", ylim = c(0, top * 1.5), names.arg = s$k, xlab = "visit", ylab = "visits in the year before", main = "prior visits and readmitted label")
  points(bp, rep(top * 1.3, nrow(s)), pch = 19, cex = 1.3, col = rcol[s$readmitted])
  legend("topleft", c("inpatient", "emergency", "outpatient"), fill = c("darkturquoise", "plum", "gray80"), border = "white", bty = "n", horiz = TRUE, cex = 0.7)

  plot(s$k, s$time_in_hospital, type = "b", pch = 19, col = "darkturquoise", ylim = c(0, 14), xlab = "visit", ylab = "days", main = "days in hospital")
  abline(h = mean(f$time_in_hospital), lty = 2, col = "gray40")
  plot(s$k, s$num_medications, type = "b", pch = 19, col = "darkturquoise", ylim = c(0, max(s$num_medications, 30)), xlab = "visit", ylab = "medications", main = "number of medications")
  abline(h = mean(f$num_medications), lty = 2, col = "gray40")
  plot(s$k, s$num_lab_procedures, type = "b", pch = 19, col = "darkturquoise", ylim = c(0, max(s$num_lab_procedures, 80)), xlab = "visit", ylab = "lab procedures", main = "number of lab procedures")
  abline(h = mean(f$num_lab_procedures), lty = 2, col = "gray40")
  plot(s$k, s$number_diagnoses, type = "b", pch = 19, col = "darkturquoise", ylim = c(0, 16), xlab = "visit", ylab = "diagnoses", main = "number of diagnoses")
  abline(h = mean(f$number_diagnoses), lty = 2, col = "gray40")

  #yes/no facts: an empty plot, then a filled square wherever the fact is true
  par(mar = c(4, 9, 2.5, 1))
  plot(NA, xlim = c(1, nrow(s)), ylim = c(0.5, length(flag_cols) + 0.5), yaxt = "n", xlab = "visit", ylab = "", main = "yes/no per visit")
  axis(2, at = 1:length(flag_cols), labels = flag_names, las = 1, cex.axis = 0.8)
  for (j in 1:length(flag_cols)) {
    yes = s[[flag_cols[j]]]
    points(s$k, rep(j, nrow(s)), pch = 0, col = "gray80")
    points(s$k[yes], rep(j, sum(yes)), pch = 15, col = "darkturquoise")
  }

  mtext(paste0("patient ", top5[i], " (", s$gender[1], ", ", s$race[1], ", age ", s$age[1], " at visit 1, ", nrow(s), " visits)"), outer = TRUE, font = 2)
  #dev.off()
}
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0), mar = c(5.1, 4.1, 4.1, 2.1))  #back to normal


# 7. which variables make these patients stand out? ----
#five patients is too few to trust, so the 1,437 visits of the 97 patients with 11+
#visits are checked too. both are compared with the 54,745 patients who came once.
#the SMD (difference in means over the SD of the single visit patients) puts days,
#counts and yes/no shares on one scale. roughly 0.2 is small, 0.5 medium, 0.8 large
ext_vars = c("number_inpatient", "number_emergency", "number_outpatient", "time_in_hospital", "num_lab_procedures", "num_procedures", "num_medications", "number_diagnoses", "a1c_tested", "a1c_high", "glu_tested", "insulin_used", "med_change", "diabetes_med", "diag_diabetes", "came_via_er", "emergency_type", "home_discharge", "age_mid", "female", "african_american", "medicare", "medicaid", "payer_missing")
in_top5 = d$patient_nbr %in% top5
in_11 = d$n >= 11
in_single = d$n == 1
ext = data.frame(variable = ext_vars, top5 = NA, visits11 = NA, single = NA, smd_top5 = NA, smd_11 = NA)
for (i in 1:length(ext_vars)) {
  x = as.numeric(d[[ext_vars[i]]])
  ext$top5[i] = mean(x[in_top5])
  ext$visits11[i] = mean(x[in_11])
  ext$single[i] = mean(x[in_single])
  ext$smd_top5[i] = (ext$top5[i] - ext$single[i]) / sd(x[in_single])
  ext$smd_11[i] = (ext$visits11[i] - ext$single[i]) / sd(x[in_single])
}
ext = ext[order(-abs(ext$smd_11)), ]
ext[, 2:6] = round(ext[, 2:6], 2)
print(ext, row.names = FALSE)  # means and SMD, biggest difference first

#what stands out in the 11+ group: the prior visit counts by far (partly circular,
#they count the very visits that make these patients frequent), younger age (56
#against 65), payer missing less often and more Medicaid, 78% arriving through the
#ER against 52%, diabetes as the main diagnosis 20% against 8%, and more insulin
#and medication changes. days in hospital, labs, medications and the lab tests do
#not stand out. the high female share is only the top 5 (51% in the 11+ group)
#
#the chart leaves out the three prior visit counts because they would squash the rest
#png(file.path(fig_dir, "what_makes_frequent_visitors_different.png"), width = 1100, height = 1000, res = 130)
ch = ext[!(ext$variable %in% c("number_inpatient", "number_emergency", "number_outpatient")), ]
ch = ch[order(ch$smd_11), ]
par(mar = c(4.5, 9, 3, 1))
dotchart(ch$smd_11, labels = ch$variable, pch = NA, xlim = range(c(ch$smd_11, ch$smd_top5)), xlab = "SMD against patients with a single visit", main = "what makes frequent visitors different")  #pch = NA draws only the names and lines, the dots come next
points(ch$smd_11, 1:nrow(ch), pch = 19, col = "darkturquoise")
points(ch$smd_top5, 1:nrow(ch), pch = 4, col = "red")
abline(v = 0, lty = 2, col = "gray40")
legend("bottomright", c("patients with 11+ visits", "top 5 patients"), pch = c(19, 4), col = c("darkturquoise", "red"), bty = "n", cex = 0.8)
par(mar = c(5.1, 4.1, 4.1, 2.1))
#dev.off()

#does a variable keep rising or falling over a patient's visits? spearman with the
#visit number, NA when the variable never changes. only number_inpatient rises for
#all five, so there is no shared "getting worse" path in the stay variables
trend = matrix(NA, length(ext_vars), length(top5), dimnames = list(ext_vars, top5))
for (i in 1:length(ext_vars)) {
  for (j in 1:length(top5)) {
    s = d[d$patient_nbr == top5[j], ]
    x = as.numeric(s[[ext_vars[i]]])
    if (sd(x) > 0) {
      trend[i, j] = cor(s$k, x, method = "spearman")
    }
  }
}
print(round(trend, 2))  # spearman correlation with visit number, per patient

#the models only see the first visit. there the frequent visitors look normal on
#prior inpatient stays (0.21 against 0.17), but already differ on prior emergency
#visits (0.42 against 0.09), age (56.6 against 65.3) and arriving through the ER
#(72% against 52%). so the first visit still holds part of the picture
print(round(tapply(f$number_inpatient, f_groups, mean), 2))  # prior inpatient stays at the first visit, by total visits
print(round(tapply(f$number_emergency, f_groups, mean), 2))  # prior emergency visits at the first visit, by total visits
print(round(tapply(f$age_mid, f_groups, mean), 1))  # age at the first visit, by total visits
print(round(tapply(f$came_via_er, f_groups, mean), 3))  # share arriving via ER at the first visit, by total visits


# 7b. the full check: every column, every level ----
#section 7 used 24 hand picked columns, so here all 47 raw columns are checked, each
#category level on its own and diagnoses by their first three digits.
#levels almost nobody has are skipped because they only add noise, and a yes/no SD
#never goes below that of a 1% share, or a level held by 0.1% would get a huge SMD
#from a tiny difference.
#in section 7 every visit counts once, so the busiest patients could drive the
#result. smd_11_pat averages each patient first, so every patient counts once
all_cols = names(d)[3:49]  #race to diabetesMed, the 47 raw columns
num_cols = c("time_in_hospital", "num_lab_procedures", "num_procedures", "num_medications", "number_outpatient", "number_emergency", "number_inpatient", "number_diagnoses")
n_per_patient = tapply(d$n, d$patient_nbr, max)  #same patient order as the tapply below
single_p = n_per_patient == 1
many_p = n_per_patient >= 11
full = data.frame()
for (cc in all_cols) {
  if (cc %in% num_cols) {
    x = d[[cc]]
    levs = "(mean)"
  } else {
    x = as.character(d[[cc]])
    if (cc %in% c("diag_1", "diag_2", "diag_3")) {
      x = substr(x, 1, 3)
    }
    x[is.na(x)] = "(missing)"
    levs = unique(x)
  }
  for (l in levs) {
    if (l == "(mean)") {
      y = x
    } else {
      y = as.numeric(x == l)
    }
    if (l != "(mean)" && mean(y[in_single]) < 0.01 && mean(y[in_11]) < 0.03) {
      next
    }
    s = sd(y[in_single])
    if (l != "(mean)") {
      s = max(s, sqrt(0.01 * 0.99))
    }
    pm = tapply(y, d$patient_nbr, mean)
    full = rbind(full, data.frame(variable = cc, level = l, top5 = mean(y[in_top5]), visits11 = mean(y[in_11]), patients11 = mean(pm[many_p]), single = mean(y[in_single]), smd_top5 = (mean(y[in_top5]) - mean(y[in_single])) / s, smd_11 = (mean(y[in_11]) - mean(y[in_single])) / s, smd_11_pat = (mean(pm[many_p]) - mean(y[in_single])) / s))
  }
}
full[, 3:9] = round(full[, 3:9], 3)
print(nrow(full))  # levels compared

big = full[abs(full$smd_11) >= 0.2 | abs(full$smd_11_pat) >= 0.2, ]
big = big[order(-abs(big$smd_11_pat)), ]
print(big, row.names = FALSE)  # what stands out, biggest patient level difference first

quiet = c()
for (v in unique(full$variable)) {
  if (max(abs(full$smd_11[full$variable == v])) < 0.2 && max(abs(full$smd_11_pat[full$variable == v])) < 0.2) {
    quiet = c(quiet, v)
  }
}
print(quiet)  # columns with no real difference

#counting every patient once barely changes anything, so the findings are not just
#the busiest few. on top of section 7: insulin dose changes (Up and Down about 22%
#against 10%), Emergency/Trauma specialty, other chronic illness (COPD, kidney
#disease) and glucose above 300 stand out. race, gender, discharge disposition and
#the A1C result do not.
#weight only shows up because it is missing almost everywhere.
#with 172 levels, a few will cross 0.2 by chance, so only the ones that fit together
#(ER, emergency visits, insulin changes, chronic illness) are worth trusting


# 7c. is their diabetes worse? the detail inside the diabetes code ----
#7b only saw "250". in 250.xy the digits say more:
#  x is the complication (0 none, 1 ketoacidosis, 2 hyperosmolar, 3 coma,
#  4 kidney, 5 eyes, 6 nerves, 7 circulation, 8 other, 9 unspecified)
#  y is type and control (0 type 2, 1 type 1, 2 type 2 uncontrolled,
#  3 type 1 uncontrolled)
#the first three columns are the same as in 02_preprocessing.R, dm_acute is extra
#(ketoacidosis, hyperosmolar or coma). codes without the extra digits count as "no",
#so these shares are slight underestimates
d$dm_type1 = rep(FALSE, nrow(d))
d$dm_uncontrolled = rep(FALSE, nrow(d))
d$dm_complication = rep(FALSE, nrow(d))
d$dm_acute = rep(FALSE, nrow(d))
for (col in c("diag_1", "diag_2", "diag_3")) {
  x = d[[col]]
  x[is.na(x)] = ""
  is_dm = substr(x, 1, 3) == "250"
  digit4 = substr(x, 5, 5)  #"250.83" gives "8"
  digit5 = substr(x, 6, 6)  #"250.83" gives "3"
  d$dm_type1 = d$dm_type1 | (is_dm & digit5 %in% c("1", "3"))
  d$dm_uncontrolled = d$dm_uncontrolled | (is_dm & digit5 %in% c("2", "3"))
  d$dm_complication = d$dm_complication | (is_dm & digit4 %in% c("1", "2", "3", "4", "5", "6", "7", "8", "9"))
  d$dm_acute = d$dm_acute | (is_dm & digit4 %in% c("1", "2", "3"))
}

dm_vars = c("dm_type1", "dm_uncontrolled", "dm_complication", "dm_acute")
visit_group = cut(d$n, c(0, 1, 10, 100), labels = c("1 visit", "2 to 10", "11+"))
dm_tab = matrix(NA, length(dm_vars), 4, dimnames = list(dm_vars, c("1 visit", "2 to 10", "11+", "top 5")))
for (i in 1:length(dm_vars)) {
  x = d[[dm_vars[i]]]
  dm_tab[i, 1:3] = tapply(x, visit_group, mean)
  dm_tab[i, 4] = mean(x[in_top5])
}
print(round(dm_tab * 100, 1))  # % of visits, by group
dm_pat = matrix(NA, length(dm_vars), 2, dimnames = list(dm_vars, c("11+ patients", "single visit")))
for (i in 1:length(dm_vars)) {
  pm = tapply(d[[dm_vars[i]]], d$patient_nbr, mean)
  dm_pat[i, 1] = mean(pm[many_p])
  dm_pat[i, 2] = mean(pm[single_p])
}
print(round(dm_pat * 100, 1))  # % with every patient counted once

for (p in top5) {
  s = d[d$patient_nbr == p, ]
  codes = c(s$diag_1, s$diag_2, s$diag_3)
  print(p)  # which patient
  print(table(codes[substr(codes, 1, 3) %in% "250"]))  # their diabetes codes
}

#png(file.path(fig_dir, "diabetes_severity_by_visits.png"), width = 1100, height = 700, res = 130)
dm_plot = dm_tab * 100
b = barplot(t(dm_plot), beside = TRUE, col = c("gray80", "plum", "darkturquoise", "red"), border = "white", ylim = c(0, max(dm_plot) * 1.2), names.arg = c("type 1", "uncontrolled", "complication", "acute complication"), ylab = "% of visits")
text(b, t(dm_plot), round(t(dm_plot), 1), pos = 3, cex = 0.7)
legend("topleft", c("1 visit", "2 to 10 visits", "11+ visits", "top 5 patients"), fill = c("gray80", "plum", "darkturquoise", "red"), border = "white", bty = "n", cex = 0.8)
#dev.off()

#yes, clearly worse. every patient counted once, 11+ against single visit: type 1
#13.4% vs 5.7%, uncontrolled 14.3% vs 8.0%, any complication 25.9% vs 10.7%, acute
#8.4% vs 2.9%. patients with 2 to 10 visits look like single visit patients, so it
#only shows from 11 visits on. their burden is unstable diabetes and how often they
#come, not how heavy each stay is. that's why dm_type1, dm_uncontrolled and
#dm_complication go into the clustering


# 8. the lab tests: are they a good measure of how sick someone is? ----
#at the first visit A1C is missing for 81.8% and glucose for 95.2%, and the A1C
#result barely moves the readmission rate. so the tests cant carry the clustering
#on their own
print(round(prop.table(table(f$A1Cresult)), 3))  # A1C results at the first visit
print(round(prop.table(table(f$max_glu_serum)), 3))  # glucose serum results at the first visit
print(round(mean(f$A1Cresult == "None" & f$max_glu_serum == "None"), 3))  # share with neither test
print(round(tapply(f$readmitted == "<30", f$A1Cresult, mean), 3))  # <30 rate by A1C result


# 9. do the demographics stay the same across visits? ----
#mostly. race changes for 249 patients (probably typos) and age moves up a band for
#1,574, which is normal over ten years. a patient level table would keep the first value
race_pairs = unique(d[, c("patient_nbr", "race")])
print(length(unique(race_pairs$patient_nbr[duplicated(race_pairs$patient_nbr)])))  # patients with more than one race value
age_pairs = unique(d[, c("patient_nbr", "age")])
print(length(unique(age_pairs$patient_nbr[duplicated(age_pairs$patient_nbr)])))  # patients with more than one age band


# 10. patients who died or went to hospice ----
#they carry information about how sick people are, but every death has the label NO
#because a dead patient cant come back. in a readmission model they would teach
#"very sick and died means low risk", so they stay out of the classification.
#hospice patients can come back (16 of 461 within 30 days)
disch = rep("alive, not hospice", nrow(d))
disch[d$discharge_disposition_id %in% c(11, 19, 20, 21)] = "died"
disch[d$discharge_disposition_id %in% c(13, 14)] = "hospice"
d$disch = disch
f = d[d$k == 1, ]  #rebuild f so it has the new column
print(table(f$disch, f$readmitted))  # labels by discharge group, first visit
print(round(tapply(f$readmitted == "<30", f$disch, mean), 4))  # <30 rate by discharge group
print(round(tapply(f$age %in% c("[70-80)", "[80-90)", "[90-100)"), f$disch, mean), 3))  # share aged 70+

#13 death visits are followed by a later visit, which cant be real. they dont matter
#with first visits only
print(sum(d$disch == "died" & !d$last))  # deaths followed by another visit


# 11. how small do clusters get once we fit a model in each one? ----
#a cluster with 1,500 test patients has about 135 readmissions. with the Hanley
#McNeil formula an AUC around 0.65 then has a 95% interval of about plus or minus
#0.05, so small differences between a cluster model and the global one wont show
rate = mean(f$readmitted[f$disch == "alive, not hospice"] == "<30")
cl_size = 1500
n1 = round(cl_size * rate)
n0 = cl_size - n1
auc = 0.65
q1 = auc / (2 - auc)
q2 = 2 * auc^2 / (1 + auc)
se_auc = sqrt((auc * (1 - auc) + (n1 - 1) * (q1 - auc^2) + (n0 - 1) * (q2 - auc^2)) / (n1 * n0))
print(n1)  # readmissions in a cluster of 1,500 test patients
print(round(1.96 * se_auc, 3))  # half width of the 95% interval for the AUC


# 12. what this means for the rest of the analysis ----
#keep only the first visit per patient. with repeat visits the label mostly tells
#whether another visit follows, and the same person would sit in both train and test.
#
#frequent visitors differ on how often they come and on how unstable their diabetes
#is, not on how heavy each stay is. so the clustering uses three groups of columns:
#  how often: number_inpatient, number_emergency, number_outpatient
#  how heavy: time_in_hospital, num_lab_procedures, num_procedures, num_medications,
#  number_diagnoses
#  diabetes control: insulin, change, diabetesMed, A1Cresult, diabetes as the main
#  diagnosis, dm_type1, dm_uncontrolled, dm_complication
#demographics (age, gender, race, payer) only describe the clusters afterwards.
#the counts are skewed, so they need a log and scaling first or they dominate the
#distances. deaths stay in the clustering but not in the classification
