# Hospital Readmission Penalty Fairness Analysis

**Messy Data and Machine Learning · NYU**

**Team:** Xiaoning Hu · Ye Liu · Congying Wang

## Overview

This project examines the Hospital Readmissions Reduction Program (HRRP), a CMS policy that financially penalizes hospitals with excess 30-day readmission rates. Using three integrated public datasets (HRRP penalty data, CMS Hospital General Information, and County Health Rankings community data), the analysis asks whether hospitals serving socioeconomically disadvantaged communities are unfairly penalized, and whether historical performance data improves prediction of future penalties.

## Methods

- Merged and cleaned 620 variables across 5,381 hospitals; reduced to 147 predictors through missing-data filtering, near-zero-variance filtering, correlation filtering, and leakage removal
- Trained and compared three classifiers: LASSO logistic regression, Random Forest, and XGBoost (best AUC = 0.734)
- Conducted a risk-adjusted fairness analysis (chi-square test + logistic regression controlling for hospital quality)
- Nested model comparison to test whether FY2022 historical readmission data improves prediction (AIC improvement of 189 points, p < .001)
- Built a four-tier early warning risk stratification system for hospital administrators

## Key Findings

- Raw penalty rates are higher in disadvantaged communities, but this disparity disappears after adjusting for hospital quality — the HRRP does not appear to systematically penalize hospitals based on the populations they serve
- Historical readmission performance is a strong, independent predictor of future penalties
- Hospital quality rating is the single most influential predictor across all three models

## Data Sources

- [CMS Hospital Readmissions Reduction Program](https://data.cms.gov/provider-data/dataset/ypbt-wvdk)
- [CMS Hospital General Information](https://data.cms.gov/provider-data/dataset/xubh-q36u)
- [County Health Rankings & Roadmaps](https://www.countyhealthrankings.org/health-data)

Data files are not included in this repository due to size; download directly from the links above.

## Files

- `data_preparation.R` — loads, cleans, and merges the three source datasets
- `modeling.R` — feature selection pipeline and model training (LASSO, Random Forest, XGBoost)
- `analysis.R` — fairness analysis, improvement analysis, and early warning system application
- `Executive_Summary.pdf` — plain-language summary of findings for a general audience
- `Technical_Appendix.pdf` — full technical write-up with methods and detailed results
