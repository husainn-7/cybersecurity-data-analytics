# Cybersecurity Data Analytics

### Large-Scale Data Cleaning, Integration and Statistical Analysis in R

![R](https://img.shields.io/badge/Language-R-blue)
![Records](https://img.shields.io/badge/Records-592258-gold)
![Visualizations](https://img.shields.io/badge/Visualizations-14-green)

## Overview

An end-to-end cybersecurity data analytics project investigating
website defacement records, operational downtime, ransom amounts
and reported financial losses.

The project integrates three datasets provided in CSV, Excel and
tab-separated text formats, implementing a reproducible data
processing pipeline using R.

## Project Results

| Metric | Result |
|---|---:|
| Original records | 592,765 |
| Integrated records | 592,258 |
| Exact duplicates removed | 507 |
| Record retention | 99.91% |
| Original variables | 10 |
| Integrated variables | 33 |
| Invalid dates after cleaning | 0 |
| Quality-flagged records | 11,319 |
| Statistical analysis records | 591,644 |
| Analytical visualizations | 14 |

## Analytical Dashboard

![Dashboard](visualizations/09_analytical_dashboard.png)

## Data Processing Pipeline

```mermaid
flowchart TD
    A[CSV Dataset] --> D[Data Import]
    B[Excel Dataset] --> D
    C[TXT Dataset] --> D
    D --> E[Data Quality Audit]
    E --> F[Cleaning and Standardisation]
    F --> G[Dataset Integration]
    G --> H[Feature Engineering]
    H --> I[Exploratory Data Analysis]
    I --> J[Statistical Analysis]
    J --> K[Machine Learning Dataset Preparation]
```

## Data Cleaning Methodology

- Multi-format dataset ingestion
- Missing-value indicator standardisation
- Exact within-source duplicate removal
- Excel serial date conversion
- Country name standardisation
- Web server and encoding normalisation
- Numerical format validation
- Negative-value treatment
- Extreme-value flagging
- Preservation of original numerical observations
- Source provenance tracking

Missing numerical observations are preserved rather than
indiscriminately imputed.

## Feature Engineering

The integrated dataset contains calendar-based features,
server family classifications, missing-value indicators,
record identifiers and numerical quality flags.

## Statistical Analysis

Pearson and Spearman correlations were calculated independently
for each dataset.

### Pearson Correlations

| Relationship | Part 1 | Part 2 | Part 3 |
|---|---:|---:|---:|
| Ransom vs Loss | 0.660 | 0.906 | 0.921 |
| Downtime vs Loss | 0.381 | 0.212 | 0.182 |
| Ransom vs Downtime | 0.00481 | 0.00004 | -0.00088 |

The modern datasets exhibit strong associations between ransom
and reported financial loss.

These relationships do not establish causation and may reflect
underlying dataset generation mechanisms.

![Correlation Analysis](visualizations/11_correlation_heatmap.png)

## Machine Learning Preparation

Three experimental datasets were prepared using the modern
2020–2025 observations.

| Dataset | Records |
|---|---:|
| Early Prediction | 368,609 |
| Post-Incident Estimation | 361,837 |
| Matched Comparison Cohort | 361,837 |

Early prediction excludes eventual ransom and downtime.

Post-incident estimation includes these variables.

The matched cohort supports a controlled comparison between
the two feature-availability scenarios.

## Visualizations

1. Historical incident records
2. Country label distribution
3. Web server distribution
4. Missing-value heatmap
5. Downtime distribution
6. Data quality assessment
7. Downtime by server family
8. Cleaning performance
9. Combined analytical dashboard
10. Financial loss distribution
11. Correlation heatmap
12. Ransom distribution comparison
13. Downtime versus financial loss
14. Ransom versus financial loss

## Repository Structure

```text
cybersecurity-data-analytics/
├── scripts/
│   ├── 01_data_import.R
│   ├── 02_data_audit.R
│   ├── 03_data_cleaning.R
│   ├── 04_data_integration.R
│   ├── 05_exploratory_analysis.R
│   ├── 06_statistical_analysis.R
│   └── 07_ml_preparation.R
├── data/
│   ├── raw/
│   └── processed/
├── reports/
├── visualizations/
├── .gitignore
└── README.md
```

## Dependencies

```r
install.packages(c(
    "tidyverse",
    "readxl",
    "lubridate",
    "scales",
    "patchwork"
))
```

## Reproducibility

Place the three original datasets in `data/raw`.

Execute the seven R scripts sequentially from the repository root.

The source datasets and row-level processed datasets are not
redistributed with this repository.

## Limitations

- The original dataset provenance is not independently verified.
- Modern observations may contain synthetically generated data.
- Financial measurement units are incompletely documented.
- Historical and modern distributions differ substantially.
- Missing values remain in several variables.
- Country labels have not been comprehensively validated.
- Statistical correlations do not establish causal relationships.
- Incident counts are not representative global cyberattack rates.

This project is intended for educational data science and
experimental machine learning research.

## Author

Hussain Muntaha

Computer Science — Artificial Intelligence

Portfolio: https://husainn-7.github.io/

GitHub: https://github.com/husainn-7
