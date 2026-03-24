# Mental Health in Tech: OSMI Survey Analysis (2020-2023)

An analysis of the [Open Sourcing Mental Illness (OSMI)](https://osmhhelp.org/research.html) tech survey data from 2020-2023, exploring factors that influence mental health treatment-seeking behavior among tech workers.

## Overview

481 tech survey respondents were analyzed to understand the challenges around mental health in the tech industry. The primary research question: **What factors influence whether a tech worker seeks treatment from a mental health professional?**

### Key Findings

- **Family history** is a strong predictor of treatment-seeking behavior (odds ratio ~9, Chi-square p < 0.05)
- **Employer-provided mental health benefits** are associated with higher likelihood of seeking treatment (odds ratio ~3)
- Tech workers who sought treatment were more willing to share their mental health status with friends and family (Wilcoxon rank-sum, p = 7.4x10^-4)

## Project Structure

```
├── load.R              # Data loading and cleaning (script 1 of 3)
├── checking.R          # Exploratory data analysis (script 2 of 3)
├── analysis.R          # Bivariate and multivariate analysis (script 3 of 3)
├── summary.Rmd         # R Notebook combining all three scripts
├── summary.html        # Rendered report
├── 2020-2023.csv       # OSMI survey data by year
├── figures/            # Generated plots
└── archive/            # Older survey data (2019)
```

## Methods

| Method | Purpose |
|---|---|
| Wilcoxon Rank-Sum Test | Treatment-seeking vs. willingness to share with friends/family |
| Chi-Square Test | Family history vs. treatment-seeking behavior |
| Logistic Regression (GLM) | Multivariate model predicting treatment-seeking from family history, mental health benefits, age, and gender |

Assumptions were checked for each test including multicollinearity (VIF), sample size adequacy, and distribution shape.

## Variables of Interest

- **Outcome:** Whether the respondent has sought treatment from a mental health professional
- **Predictors:** Family history of mental illness, employer mental health benefits, age, gender, willingness to share with friends/family, workplace response to mental health issues

## How to Run

1. Open `summary.Rmd` in RStudio
2. Knit to HTML to reproduce the full report

**Required R packages:** `dplyr`, `ggplot2`, `stringr`, `skimr`, `gtsummary`, `tidyr`, `car`, `pwr`, `rstatix`, `GGally`

## Data Source

[OSMI Mental Health in Tech Survey](https://osmhhelp.org/research.html) - annual surveys collecting data on mental health attitudes and experiences in the tech workplace.

## Author

Kyle Suico
