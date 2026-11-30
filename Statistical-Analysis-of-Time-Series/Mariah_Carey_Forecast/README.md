# Mariah Carey Forecasting Challenge

The objective of this forecasting challenge is to predict the Google Trends search interest in Mariah Carey for December 2026, using only monthly observations available up to October 2026.

## Methodology

The empirical analysis is conducted in R and includes:

- Data cleaning and exploratory time series analysis.
- Seasonal decomposition and ACF/PACF analysis.
- Modelling deterministic seasonality through monthly dummy variables.
- Modelling stochastic seasonal persistence through a seasonal autoregressive component.
- Model selection based on AIC and BIC.
- Residual diagnostics and out-of-sample forecasting.

## Forecast Results

| Statistic | Value |
|---|---:|
| December 2026 forecast | 38.18 |
| 95% prediction interval – Lower bound | 31.37 |
| 95% prediction interval – Upper bound | 44.99 |

A two-step-ahead forecast is produced to comply with the October 2026 information cutoff.

## Replication

The R script and the original dataset are provided to ensure the reproducibility of the empirical analysis and forecasting results.
