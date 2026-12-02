# Cluster-Aware Machine Learning for Hospital Readmission Prediction

MSc in Business Analytics thesis project. It studies 30-day hospital readmission in patients
with diabetes, using classification models, patient clustering, and a per-cluster evaluation of
how well the models work for different patient groups.

## Dataset

*Diabetes 130-US Hospitals for Years 1999–2008*, UCI Machine Learning Repository (ID 296).
101,766 hospital encounters from 71,518 patients. See [`data/README.md`](data/README.md) for the
source, citation, and file descriptions.

The target is `readmit30`: whether the patient was readmitted within 30 days of discharge.
About 9% of patients were readmitted, so the classes are imbalanced.

## Research questions

1. How well can machine learning models predict 30-day readmission?
2. Can meaningful patient subgroups be found with clustering on mixed-type data?
3. Do model performance, calibration, and the main risk factors differ across those subgroups?
4. Does the model work equally well across race, gender and age groups?

## Repository layout

```
msc-thesis/
├── data/
│   ├── raw/          source data: diabetic_data.csv, IDS_mapping.csv
│   └── processed/    modelling dataset and the classification and clustering tables
├── R/
│   ├── 01_eda.R              exploratory data analysis
│   ├── 01b_patient_history.R repeat visits and the patients who return most often
│   ├── 02_preprocessing.R    cohort selection, cleaning, feature engineering, train/test split
│   ├── 02b_datasets.R        separate tables for classification and clustering
│   ├── 03_classification.R   global classification models (logistic regression, elastic net,
│   │                         random forest, xgboost), DeLong tests and SHAP
│   ├── 04_clustering.R       k-prototypes clustering of patients and cluster profiles
│   ├── 05_cluster_models.R   global models compared with models refit inside each cluster
│   ├── 06_cluster_shap.R     SHAP risk drivers in each cluster
│   └── 07_fairness.R         performance and calibration by race, gender and age
├── python/           Python package scaffold (src/thesis)
├── outputs/
│   ├── figures/R/    figures produced by the R scripts
│   ├── tables/R/     summary tables produced by the R scripts
│   └── models/       saved models (not tracked)
├── msc-thesis.Rproj
└── pyproject.toml
```

## Data preparation

- One encounter per patient (the first visit), so each patient appears once.
- Diagnoses are grouped into ICD-9 chapters following Strack et al. (2014).
- Rare categories are grouped, and missing values are kept as their own category.
  No imputation is used.
- Medication columns used by fewer than 1% of patients are removed.
- 80/20 train/test split, stratified on the outcome, with seed `222`.
  The clustering inputs are scaled with the mean and SD of the training set only.

## How to run

### R

R 4.5 or later. Open `msc-thesis.Rproj` in RStudio and run the scripts in order, from the
project root:

1. `R/01_eda.R`
2. `R/01b_patient_history.R`
3. `R/02_preprocessing.R`
4. `R/02b_datasets.R`
5. `R/03_classification.R`
6. `R/04_clustering.R`
7. `R/05_cluster_models.R`
8. `R/06_cluster_shap.R`
9. `R/07_fairness.R`

The first three scripts ask for `data/raw/diabetic_data.csv` through a file dialog and use
base R only. `02b_datasets.R` reads `data/processed/model_data.rds` and also uses base R only.
`03_classification.R` asks for `data/processed/classification_data.rds` and needs the
packages caret, glmnet, randomForest, xgboost and pROC.

`04_clustering.R` asks for `data/processed/clustering_data.rds` and needs ClustOfVar,
clustMixType, cluster and mclust. `05_cluster_models.R`, `06_cluster_shap.R` and `07_fairness.R`
ask for `data/processed/classification_data.rds` and read the models saved by the earlier
scripts in `outputs/models/`. That folder is not tracked, so run `03` and `04` first.
`05` needs caret, glmnet, xgboost and pROC; `06` needs xgboost and glmnet; `07` uses base R only.

### Python

```bash
uv sync
```

This creates a `.venv` with Python 3.12 and installs the `thesis` package in editable mode.

## Data use

The dataset is publicly available from the UCI Machine Learning Repository. Please cite
Strack et al. (2014) when using it.
