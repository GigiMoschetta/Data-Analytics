<div align="center">

# Data Analytics

**Statistical analysis of obesity levels and medical insurance charges**

![R](https://img.shields.io/badge/R-4.3-276DC3?logo=r&logoColor=white)
![Docker](https://img.shields.io/badge/Docker-ready-2496ED?logo=docker&logoColor=white)
![Dataset](https://img.shields.io/badge/Dataset-2111_records-green)

*Data Analytics project — University of Trieste (UniTS)*

</div>

---

## Contents

| Script | Description |
|---|---|
| [`analysis/obesity_analysis.R`](#obesity-level-analysis) | EDA · correlation · PAM clustering · linear regression on BMI |
| [`analysis/homework2_insurance.R`](#insurance-charges-regression) | Simple and multiple linear regression on medical charges |

---

## Obesity Level Analysis

**Dataset:** `data/obesity_dataset.csv` — 2111 records, 17 attributes (77% synthetic via SMOTE).  
Individuals from Mexico, Peru and Colombia, labelled with 7 obesity categories.

**Key steps:**

1. **Data cleaning** — rounding synthetic decimals, converting integer-coded variables to ordered factors
2. **Correlation analysis** — chi-square (categorical×categorical), ANOVA (categorical×numeric), Pearson (numeric×numeric)
3. **BMI analysis** — descriptive statistics, scatterplots conditioned on all categorical variables, ANOVA p-values
4. **Clustering (PAM)** — elbow method selects k=4; medoid neighbourhood profiling reveals lifestyle patterns per BMI group
5. **Linear regression** — univariate models (AIC selection: `family_history_with_overweight` best single predictor), multivariate models with dietary habits and physical activity, response transformations (log, inverse, square)

**Main finding:** dietary habits conditioned on individual description explain ~62% of BMI variance (R² = 0.62), outperforming physical activity models (~49%).

---

## Insurance Charges Regression

**Dataset:** `data/insurance.csv` — 1338 records, medical insurance costs.

**Key steps:**

1. Pairwise correlation and GGally matrix
2. Simple regression: `log(charges) ~ age` (R² ≈ 8% raw, improved with log transform)
3. Add `smoker` variable and `age × smoker` interaction
4. AIC / ANOVA model comparison
5. Prediction for a 40-year-old smoker vs. non-smoker

---

## Run with Docker

```bash
git clone https://github.com/GigiMoschetta/Data-Analytics.git
cd Data-Analytics
docker compose run r-analysis
```

To run the insurance homework instead:

```bash
docker compose run r-analysis Rscript analysis/homework2_insurance.R
```

---

## Manual Setup

```r
install.packages(c(
  "ggplot2", "GGally", "cowplot", "corrplot", "patchwork",
  "RColorBrewer", "lattice", "grid", "gridExtra", "cluster",
  "DescTools", "lmtest", "gvlma"
))
```

Then open `analysis/obesity_analysis.R` or `analysis/homework2_insurance.R` in RStudio and run.

---

## Tech Stack

`R 4.3` · `ggplot2` · `cluster (PAM)` · `lmtest` · `gvlma` · `Docker (rocker/tidyverse)`
