# Clinical Risk Prediction Pipeline (R)

Reproducible R pipeline for developing and evaluating a clinical risk prediction model for **endometrial malignancy** in premenopausal women with abnormal uterine bleeding (AUB). Outputs are aligned with TRIPOD reporting standards for prediction model studies.

**Repository:** https://github.com/harrisonjackson01-blip/clinical-risk-prediction-pipeline

**Data available at:** https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/BTRWYC&version=3.1

> **Note:** This repository contains the analysis code and example outputs. Patient-level data is not included; see [`data/README.md`](data/README.md).

## Quick start

```bash
cd automated_data_analysis
Rscript run_all.R
```

Or interactively in R:

```r
source("run_all.R")
```

## Prerequisites

- R (>= 4.2 recommended)
- Packages installed automatically by `setup.R`
- Optional: [Quarto](https://quarto.org/) for report rendering (falls back to `rmarkdown`)

## Inputs

| Input | Location |
|-------|----------|
| Tabular data | `data/raw_dataset.xlsx` (copy of the study Excel file; see below) |
| Study background | `background.md` |
| Analysis settings | `config.yml` |

### Data setup

The original file is named `.XLS` but is an Excel 2007+ workbook. `readxl` cannot read xlsx content under a `.XLS` extension, so copy it into the project:

```bash
cp "/path/to/Dataset Novel Risk Prediction Score.XLS" data/raw_dataset.xlsx
```

Update `config.yml` → `data.path` if you use a different location.

## Outputs

| Output | Path |
|--------|------|
| Cleaned dataset | `outputs/data/cleaned_data.rds` |
| Table 1 (baseline characteristics) | `outputs/tables/table1_baseline.csv` |
| Univariate OR table | `outputs/tables/univariate_or.csv` |
| Model coefficients & performance | `outputs/tables/model_*.csv` |
| Figures (ROC, calibration, DCA, nomogram, etc.) | `outputs/figures/` |
| HTML report | `report/report.html` |

## Pipeline steps

1. **Load & clean** (`R/01_load_clean.R`) — read Excel, drop leakage/constant columns, impute missing values
2. **Summary table** (`R/02_summary_table.R`) — Table 1 stratified by outcome
3. **Univariate analysis** (`R/03_univariate.R`) — Firth logistic ORs and forest plot
4. **Risk model** (`R/04_model.R`) — penalised logistic regression, bootstrap validation, clinical metrics
5. **Report** (`report/report.qmd`) — Methods, Results, Limitations

## Configuration

Edit `config.yml` to change:

- Data path and sheet name
- Variables to drop or include in univariate/model analysis
- Human-readable variable labels
- Bootstrap replications and imputation method

## Statistical approach

- **Model**: Firth penalised logistic regression (handles rare events and separation)
- **Predictors**: Pre-specified from literature (age, BMI, endometrial thickness)
- **Validation**: Bootstrap optimism correction (no train/test split at n=209, 13 events)
- **Metrics**: AUC, calibration slope/intercept, Brier score, decision-curve analysis

## Tests

```r
testthat::test_dir("tests")
```

## Important limitations

This dataset has only **13 outcome events**. The pipeline is designed for transparent, conservative analysis with prominent limitations. **Do not use the model for clinical decision-making without external validation.**
