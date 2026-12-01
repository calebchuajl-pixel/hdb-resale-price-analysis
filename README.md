# Singapore HDB Resale Price Analysis

**Econometric analysis and predictive modelling using R**

## Overview

This self-initiated project uses **243,874 Singapore HDB resale transactions (January 2017–October 2026)** to investigate how housing characteristics relate to resale prices. Six ordinary least squares (OLS) regression specifications were developed progressively, followed by econometric diagnostics and out-of-sample prediction tests.

The project was undertaken to learn R through hands-on analysis of real-world data, with ChatGPT used as an interactive tutor for R programming, statistical concepts, debugging, and interpretation.

## Data and preparation

**Data source:** Singapore Housing & Development Board (HDB), *Resale Flat Prices Based on Registration Date from Jan-2017 Onwards*, available through [data.gov.sg](https://data.gov.sg/).

**Dataset coverage:** January 2017 – October 2026 (243,874 transactions).

The analysis uses a fixed snapshot of the dataset ending in October 2026. As the official dataset is updated regularly, downloading the latest version may produce different observations and regression results.

The dataset contains transaction prices and housing characteristics including town, flat type, floor area, storey range, remaining lease, and flat model. The dependent variable is **resale price (SGD)**.

For regression analysis, storey ranges were represented by their midpoints (e.g., `10 TO 12` → `11`), and remaining lease durations were converted from years and months into decimal years. Town, flat type, and flat model were treated as categorical predictors.

**Data source:** `HDB_Resale.csv` (original publication URL and redistribution terms to be confirmed before publishing the raw CSV).

## Regression analysis

The analysis builds up six OLS specifications:

| Model | Variables included | In-sample R² |
|---|---|---:|
| 1 | Floor area | 0.3157 |
| 2 | + Town | ~0.474 |
| 3 | + Flat type | ~0.499 |
| 4 | + Storey midpoint | 0.5634 |
| 5 | + Remaining lease | 0.6325 |
| 6 | + Flat model | 0.6509* |

*Models 1–5 were fitted on the full dataset; Model 6 was fitted on the training subset, so its R² is not directly comparable on an identical sample.*

In Model 5, holding other included characteristics constant, an additional square metre of floor area was associated with approximately **S$3,948** higher resale price, an additional storey with **S$6,065**, and an additional year of remaining lease with **S$4,710**. These are conditional associations, **not causal effects**.

### Econometric diagnostics

- **Multicollinearity:** VIF and auxiliary regressions showed that floor area is strongly related to flat type (floor-area VIF ≈ 12.89 in Model 3).
- **Heteroskedasticity:** Residual plots and Breusch–Pagan tests indicated non-constant error variance; HC1 robust standard errors were used for inference.
- **Correlation analysis:** Storey midpoint and remaining lease had a raw correlation of approximately 0.273 and a partial correlation of approximately 0.289 after controlling for floor area, town, and flat type.

## Predictive modelling

Using `set.seed(123)`, observations were randomly split into **80% training (195,099)** and **20% testing (48,775)**. Models 5 and 6 were evaluated on the same held-out test set.

| Test metric | Model 5 | Model 6 |
|---|---:|---:|
| R² | 0.6344 | **0.6532** |
| MAE | S$95,086 | **S$92,795** |
| RMSE | S$117,590 | **S$114,527** |

Adding `flat_model` improved all three test metrics. Nevertheless, substantial prediction errors remained for some expensive and unusual flats. For transactions with **actual resale prices ≥ S$1 million**, the average signed prediction error declined from approximately **+S$286,225** (Model 5) to **+S$261,876** (Model 6). Because this group is defined by actual prices, this pattern should not be interpreted by itself as proof of systematic model bias.

## Limitations

The linear models do not capture all property-specific characteristics, such as renovation quality or precise proximity to amenities. The random train/test split evaluates performance on held-out transactions from the same dataset, **not** forecasting accuracy for future periods. Results are observational and do not establish causal effects.

## Reproducing the analysis

1. Install R and the packages `tidyverse`, `car`, `broom`, `lmtest`, and `sandwich`.
2. Place `HDB_Resale.csv` and `HDB_Analysis_GitHub` in the same working directory.
3. Set that directory as the R working directory and run the script in order.

The script includes the exploratory analysis, six regression specifications, econometric diagnostics, prediction metrics, and diagnostic plots. Package installation is required only once.

## AI acknowledgement

ChatGPT was used extensively as an interactive learning assistant for coding guidance, econometric explanations, debugging, and interpretation. This is a self-directed learning project completed with AI assistance, not a claim of wholly unaided programming.

## Model Visualisations

### Actual vs Predicted Resale Prices

The red diagonal line represents perfect predictions. The model captures
the general relationship between actual and predicted prices but tends
to underpredict some high-value transactions.

![Actual vs Predicted Prices](Actual%20vs%20Predicted%20Price.png)

### Prediction Errors vs Predicted Prices

Prediction errors are distributed around zero, but their spread varies
across predicted price levels, suggesting non-constant error variance.

![Prediction Errors](Predicted%20Error%20vs%20Predicted%20Price.png)

