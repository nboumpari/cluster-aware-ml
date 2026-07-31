# Cluster-Aware Machine Learning for Hospital Readmission Prediction

*A study of patient heterogeneity using classification and unsupervised learning.*

MSc in Business Analytics thesis project.

**Dataset:** *Diabetes 130-US Hospitals for Years 1999–2008*, UCI ML Repository (ID 296).

## Research questions

1. Can ML algorithms accurately predict 30-day hospital readmission?
2. Can meaningful patient subgroups be identified using clustering?
3. Do classification models perform differently across patient clusters?
4. Which patient characteristics matter most within each cluster?

## Repository layout

```
msc-thesis/
├── data/
│   ├── raw/          source data: diabetic_data.csv, IDS_mapping.csv
│   ├── interim/      partially cleaned data
│   ├── processed/    analysis-ready data
│   └── external/     third-party reference data
├── R/                R analysis scripts (open msc-thesis.Rproj in RStudio)
├── python/
│   └── src/thesis/   shared helper package
└── outputs/
    └── figures/{R,python}/     tables/{R,python}/     models/{R,python}/  (models git-ignored)
```

## Setup

### Python
```bash
uv sync
```
Creates `.venv` with Python 3.12 and every dependency, and installs `thesis` in editable mode.

### R
Open `msc-thesis.Rproj` in RStudio.
