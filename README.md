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

## Team

Solo project by Wen Jialu (2451316). Process management evidence: git commit history, architecture decision records (docs/adr/), and AI-assisted workflow logs reported in the project report.
