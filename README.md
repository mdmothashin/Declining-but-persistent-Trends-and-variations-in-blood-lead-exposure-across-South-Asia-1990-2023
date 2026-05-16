# South Asia Lead Exposure Trend Analysis (GBD 2023)

## Overview
This repository contains a reproducible R-based analytical pipeline to examine temporal trends in lead exposure across South Asia using data from the Global Burden of Disease Study 2023 (IHME).

The workflow integrates country-level estimates from Afghanistan, Bangladesh, Bhutan, India, Maldives, Nepal, Pakistan, and Sri Lanka and generates population-weighted regional estimates for South Asia.

---

## Data Source
Global Burden of Disease Study 2023 (IHME), Lead Exposure Estimates (1990–2023)

---

## Methodological Approach

The analysis is conducted in two main stages:

### 1. South Asia Regional Construction
- Country-level estimates are combined
- Population-weighted aggregation is applied:
  - Mean, upper, and lower estimates are weighted by population size
- Produces a harmonized South Asia dataset

### 2. Statistical Modeling
The aggregated dataset is analyzed using:

- Linear regression to estimate temporal trends  
- Polynomial regression to assess nonlinear patterns  
- Segmented regression to identify structural breakpoints in trends  

---

## Repository Structure

- `01_south_asia_pipeline.R` → Data processing and regional aggregation  
- `02_trend_modeling.R` → Statistical analysis and modeling  

---

## Outputs
The pipeline generates:
- South Asia aggregated dataset  
- Regression summaries  
- Model comparison results (AIC, BIC, R²)  
- Breakpoint estimates from segmented regression  

All outputs are saved in structured result files.

---

## Software Requirements
- R (version ≥ 4.0.0)
- Packages: readxl, dplyr, tidyr, ggplot2, openxlsx, segmented

---

## Execution Order

Run scripts in sequence:

```bash
Rscript 01_countrywise pipeline.R
Rscript 02_southasia pooled pipeine.R
