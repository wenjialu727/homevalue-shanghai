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
report/         Word/PDF project report and the script that builds it
docs/           review documents, ADRs, data dictionary, app screenshots
figures/        generated plots
video/          video abstract assets
CONTEXT.md      domain glossary
LICENSE         Apache License 2.0
NOTICE          data attribution
```

Key documents: [data dictionary](docs/data-dictionary.md),
[domain glossary](CONTEXT.md), [review records](docs/),
[final report](report/2451316-统计分析与建模期末报告.pdf).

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
4. `code/04_validation.R` — 5-fold cross-validation and winsorization sensitivity → `results/`, `figures/17–18`
5. `shiny::runApp("app")` (or `Rscript run_app.R`, which serves 127.0.0.1:8787) — launch the prototype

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

## Validation (`code/04_validation.R`)

A single 70/30 split is the headline protocol; robustness is checked separately
with 5-fold cross-validation on the same cleaned data (seed 20261203).

Regression (RMSE in 10k CNY, mean ± sd over folds, pooled = all out-of-fold
predictions combined):

| Model | RMSE mean | sd | RMSE pooled | MAPE mean |
|---|---|---|---|---|
| N3 community median unit price × area | 113.1 | 3.7 | 113.1 | 9.38% |
| M1 multiple linear regression | 165.7 | 6.6 | 165.8 | 16.79% |
| M2 polynomial regression | 166.0 | 8.0 | 166.1 | 16.65% |
| M3 mixed effects | 106.7 | 4.8 | 106.8 | 8.71% |

The ordering M3 < N3 < M2 ≈ M1 holds in all five folds, and M3 fold RMSE stays
within 101.9–114.8, i.e. the single-split result is not a lucky partition. 10.2%
of test rows belong to communities absent from the training fold; M3 falls back
to the overall intercept there (`allow.new.level = TRUE`), which is the main
source of fold-to-fold variation.

Classification (AUC, `rel_area` recomputed inside each training fold only):

| Model | AUC mean | sd | AUC pooled |
|---|---|---|---|
| C1 logistic regression | 0.6695 | 0.011 | 0.6693 |
| C2 LDA | 0.6664 | 0.011 | 0.6661 |
| C3 naive Bayes | 0.6293 | 0.009 | 0.6288 |

C1 and C2 differ by 0.003, inside one standard deviation — their ordering is not
statistically meaningful; both clearly beat naive Bayes.

Winsorization sensitivity: the 1%–99% caps truncate 262 area rows and 267 total-price
rows (141 rows both), 388 unique rows (1.5%) in total. Removing them and refitting
lowers M3 test RMSE from 106.6 to 92.2 and M1 from 164.8 to 141.2, but the mean
actual price also drops from 568 to 544 (the expensive tail is removed), while
MAPE moves only 8.91% → 8.77% (M3) and 16.68% → 16.37% (M1). Winsorization
therefore changes the magnitude of absolute error, not the relative accuracy or
the model ranking.

## Deployment rule (`app/`)

M3 buys its accuracy from the community random intercept, so it only applies to
communities seen during training. For unlisted communities the intercept is
unavailable and M3 reduces to its fixed effects; measured on the test split that
regime gives RMSE 175.9 (10k CNY) against 159.8 for M1 — 10% worse.

| Regime | Share of test rows | RMSE | MAPE | Used by app |
|---|---|---|---|---|
| M3, community seen | 87.9% | 93.1 | — | yes |
| M3, community unseen | 12.1% | 175.9 | — | no |
| M1, community unseen | 12.1% | 159.8 | — | yes (fallback) |
| Mixed policy | 100% | 103.5 | — | yes |

The app therefore switches to M1, together with M1's 80% prediction interval
(measured coverage 81.7% on the unseen segment; M3 intervals cover 79.0% for seen
communities and 82.8% for unseen ones). The mix lowers overall RMSE from 106.6 to
103.5 without any extra model.

AIC/BIC in the training-set comparison table are ML for all three models:
AIC(m3) = -19154.9 in ML vs -18961.2 under REML, and the REML value is not
comparable with the AIC of `lm`.

## Prototype screenshots

The app is served at `127.0.0.1:8787` by `Rscript run_app.R`. Screenshots below
were taken from the running instance (Chrome 1440×900, headless capture).

| Tab | Screenshot |
|---|---|
| Overview | ![Overview](docs/screenshots/01-overview.png) |
| EDA | ![EDA](docs/screenshots/02-eda.png) |
| Preprocessing | ![Preprocessing](docs/screenshots/03-preprocess.png) |
| Regression | ![Regression](docs/screenshots/04-regression.png) |
| Classification | ![Classification](docs/screenshots/05-classification.png) |

Decision tab, two branches of the deployment rule:

| Community seen in training (M3 path) | Community unseen (M1 fallback) |
|---|---|
| ![Seen](docs/screenshots/06-decision-seen.png) | ![Unseen](docs/screenshots/07-decision-unseen.png) |

A community in the training set (Olympic Garden, 90 m²) returns 4.25 million CNY
with an 80% interval of 3.75–4.83 million. An unlisted community (Pudong, 90 m²)
switches to M1 and returns 5.53 million with an interval of 4.18–7.31 million,
while the mixed-effects fixed effects (5.21) and the polynomial model (5.42) are
shown for comparison.

## Team

Solo project by Wen Jialu (2451316). Process management evidence: git commit history, architecture decision records (docs/adr/), and AI-assisted workflow logs reported in the project report.

## License

Code, figures and documentation: Apache License 2.0 (see `LICENSE`).
Data: mirror of a public Lianjia dataset, Apache-2.0; attribution in `NOTICE`.
