# HomeValue Shanghai

Statistical Analysis & Modeling — course final project (Tongji University, Fall 2026).

An interactive decision-support system for Shanghai resale housing:

- **Regression** — predict a listing's asking total price (multiple linear regression baseline, polynomial and mixed-effects extensions).
- **Classification** — identify below-market ("high-value") listings, defined as unit price below the community median (logistic regression baseline, LDA and naive Bayes extensions).
- **Prototype system** — Shiny web app covering EDA, preprocessing, modeling, evaluation, and an application scenario ("enter a listing's features → get estimated price and value rating").

## Repository layout

```
data/raw        original Lianjia Shanghai listings (sh.csv, GBK encoded)
data/processed  cleaned datasets produced by preprocessing scripts
code/           analysis, preprocessing and modeling scripts
app/            Shiny prototype system
results/        model objects, metric tables and diagnostics
report/         R Markdown project report
docs/adr/       architecture decision records
figures/        generated plots
video/          video abstract assets
CONTEXT.md      domain glossary
```

## Data source

Lianjia second-hand housing listings in Shanghai: 28,201 records × 9 fields.

- Original: Heywhale 链家二手房数据集 (小鲸, 2017)
- Mirror used here: [Lianjia_Second-hand_Housing_Dataset](https://gitlab.scnet.cn:9002/dataset/yiziqinx/Lianjia_Second-hand_Housing_Dataset) (Apache-2.0)

## Getting started

Requirements: R ≥ 4.6.

```r
install.packages(c("tidyverse","car","corrplot","lme4","lmerTest","e1071","MASS","pROC",
                   "shiny","bslib","bsicons","DT","plotly","rmarkdown"))
```

Reproduce the analysis (scripts locate the project root from their own path, so the repository can be cloned anywhere):

1. `code/01_preprocess.R` — clean raw data → `data/processed`
2. `code/02_eda.R` — exploratory visualizations → `figures/`
3. `code/03_modeling.R` — regression + classification models and evaluation → `results/`
4. `shiny::runApp("app")` — launch the prototype

## Results (test set, 70/30 split, seed 20261203)

Regression — asking total price, in 10k CNY. The first two rows are model-free
baselines, included to show what the models actually add:

| Predictor | RMSE | MAE | MAPE |
|---|---|---|---|
| Global median total price | 426.6 | 263.7 | 45.8% |
| District median unit price × area | 176.0 | 103.1 | 17.4% |
| Community median unit price × area (no model) | 112.6 | 56.8 | 9.5% |
| M1 multiple linear regression | 164.8 | 96.9 | 16.7% |
| M2 polynomial regression | 164.0 | 96.2 | 16.6% |
| M3 mixed effects (community random intercept) | 106.6 | 54.4 | 8.9% |

M3 beats the community-median rule by only 5.6% RMSE. That is the honest role of
the model: it fine-tunes a community price level by area, building age and floor,
rather than predicting price from nothing. Community identity alone explains
R² = 0.8949 of log price; all remaining features add 0.0849 (ICC = 0.8217).

Classification — unit price below the community median:

| Model | AUC | Brier |
|---|---|---|
| C1 logistic regression | 0.6711 | 0.2275 |
| C2 LDA | 0.6694 | 0.2280 |
| C3 naive Bayes | 0.6368 | 0.2436 |

The key feature is `rel_area` (listing area divided by the community median area).
It raises C1 AUC from 0.6234 to 0.6711, while conventional engineered features
(log-area², age², bedroom density, listing count) add at most 0.001. Two label
limitations are documented: the label overlaps with "large unit" (area alone
gives AUC 0.5895), and dropping listings within ±2% / ±5% of the community median
raises AUC to 0.7149 / 0.7408. See `results/label_deadzone.csv`.

Diagnostics are written to `results/`: `baseline_naive.csv`,
`label_deadzone.csv`, `model_diagnostics.csv`, `metrics_reg.csv`,
`metrics_cls.csv`, `community_medians.csv`.

## Team

Solo project by Wen Jialu (2451316). Process management evidence: git commit history, architecture decision records (docs/adr/), and AI-assisted workflow logs reported in the project report.
