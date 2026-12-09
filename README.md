# NYC Real Estate Forecasting Using ARIMA

## Project Overview

Graduate-level predictive analytics project completed at Boston University for MET AD571: Business Analytics Foundations.

This project applies Autoregressive Integrated Moving Average (ARIMA) models to forecast quarterly residential real estate sales across three New York City neighborhoods using 32,126 historical transactions from 2003–2025.

## Objectives

- Analyze historical residential real estate sales patterns.
- Develop and evaluate ARIMA time series forecasting models.
- Compare forecasting performance against benchmark models.
- Generate quarterly sales projections for 2026.
- Support business decisions related to staffing, budgeting, and resource allocation.

## Technologies Used

- R
- R Markdown
- Tidyverse
- dplyr
- tidyr
- ggplot2
- lubridate
- forecast
- tseries

## Methodology

1. Integrated four relational datasets containing transaction, neighborhood, borough, and building-class information.
2. Cleaned and aggregated residential transactions into quarterly sales volumes.
3. Split 92 quarters of historical observations into 84 training quarters and 8 testing quarters for each neighborhood.
4. Conducted ADF stationarity testing and ACF/PACF analysis.
5. Selected ARIMA models using AICc and evaluated residuals using the Ljung-Box test.
6. Compared forecasting performance against exponential smoothing, naive, and seasonal naive models.
7. Generated 2026 forecasts with 80% and 95% prediction intervals.

## Key Findings

| Neighborhood | Selected Model | 2026 Forecast |
|---|---|---:|
| South Jamaica | ARIMA(0,1,0) | 244 sales |
| East New York | ARIMA(1,1,1) | Approximately 290 sales |
| St. Albans | ARIMA(3,1,0) | See technical report |

ARIMA achieved holdout RMSE within 4% of the best-performing benchmark across all three neighborhoods.

## My Contribution

Focused on South Jamaica, Queens, evaluating historical sales patterns, ARIMA model performance, forecast uncertainty, and projected residential sales for 2026.

## Running the Analysis

Install the required R packages:

`install.packages(c("tidyverse", "lubridate", "forecast", "tseries", "knitr", "rmarkdown"))`

The analysis requires the following source datasets:

- NYC_TRANSACTION_DATA.csv
- NEIGHBORHOOD.csv
- BOROUGH.csv
- BUILDING_CLASS.csv

Place the required datasets in the project directory, open the R Markdown file in RStudio, and knit the report.

## Contributors

- Nathan Moser
- Langdon Liao
- Jacobo Iglesias
- Umer Rehman

## Academic Context

Boston University Metropolitan College

M.S. Applied Business Analytics

MET AD571 – Business Analytics Foundations

December 2026
