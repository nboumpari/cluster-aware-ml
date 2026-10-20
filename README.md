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

## Repository layout

```
msc-thesis/
├── data/
│   ├── raw/          source data: diabetic_data.csv, IDS_mapping.csv
│   └── processed/    modelling dataset and scaling parameters
├── R/
│   ├── 01_eda.R              exploratory data analysis
│   ├── 01b_patient_history.R repeat visits and the patients who return most often
│   ├── 02_preprocessing.R    cohort selection, cleaning, feature engineering, train/test split
│   └── 03_classification.R   global classification models (logistic regression, elastic net,
│                             random forest, xgboost)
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
  Scaling parameters are estimated on the training set only.

## How to run

### R

R 4.5 or later. Open `msc-thesis.Rproj` in RStudio and run the scripts in order, from the
project root:

1. `R/01_eda.R`
2. `R/01b_patient_history.R`
3. `R/02_preprocessing.R`
4. `R/03_classification.R`

The first three scripts ask for `data/raw/diabetic_data.csv` through a file dialog and use
base R only. `03_classification.R` asks for `data/processed/model_data.rds` and needs the
packages caret, glmnet, randomForest, xgboost and pROC.

### Python

```bash
uv sync
```

This creates a `.venv` with Python 3.12 and installs the `thesis` package in editable mode.

## Data use

The dataset is publicly available from the UCI Machine Learning Repository. Please cite
Strack et al. (2014) when using it.
