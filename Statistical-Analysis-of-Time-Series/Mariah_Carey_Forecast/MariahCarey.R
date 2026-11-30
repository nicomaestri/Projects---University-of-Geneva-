# Mariah Carey Forecasting Challenge #
# Author: Niccolo Maestri #


mariacuriae <- read.csv("MariahCarey.csv", sep = ";")

google <- trimws(mariacuriae[, 2])
google[google %in% c("< 1", "<1")] <- "0.5" # Replace values reported as <1 with 0.5 #
google <- as.numeric(google)

stopifnot(!anyNA(google))

mariacuriae.ts <- ts(
  google,
  start = c(2004, 1),
  frequency = 12
)

mariacuriae.ts <- window(
  mariacuriae.ts,
  end = c(2026, 10)
)

stopifnot(length(mariacuriae.ts) == 274)


# Exploratory analysis #

ts.plot(
  mariacuriae.ts,
  xlab = "Date",
  ylab = "Google Trends",
  main = "Mariah Carey - Google Trends"
)

par(mfrow = c(1, 2))

acf(
  as.numeric(mariacuriae.ts),
  lag.max = 48,
  main = "ACF",
  xlab = "Lag (months)"
)

pacf(
  as.numeric(mariacuriae.ts),
  lag.max = 48,
  main = "PACF",
  xlab = "Lag (months)"
)

par(mfrow = c(1, 1))


# Additive decomposition using a centered moving average #

weights <- c(1 / 24, rep(1 / 12, 11), 1 / 24)

trend <- stats::filter(
  mariacuriae.ts,
  filter = weights,
  sides = 2
)

detrended <- mariacuriae.ts - trend

seasonal_factors <- tapply(
  as.numeric(detrended),
  cycle(mariacuriae.ts),
  mean,
  na.rm = TRUE
)

seasonal_factors <- seasonal_factors - mean(seasonal_factors)

seasonal <- ts(
  seasonal_factors[cycle(mariacuriae.ts)],
  start = start(mariacuriae.ts),
  frequency = 12
)

residual <- mariacuriae.ts - trend - seasonal

par(mfrow = c(4, 1), mar = c(2, 4, 2, 1))

plot(mariacuriae.ts, main = "Observed series", ylab = "Google Trends")
plot(trend, main = "Trend-cycle", ylab = "Trend")
plot(seasonal, main = "Seasonal component", ylab = "Seasonal")
plot(residual, main = "Irregular component", ylab = "Irregular")

par(mfrow = c(1, 2), mar = c(5, 4, 4, 2) + 0.1)

acf(
  as.numeric(na.omit(residual)),
  lag.max = 48,
  main = "Irregular Component - ACF"
)

pacf(
  as.numeric(na.omit(residual)),
  lag.max = 48,
  main = "Irregular Component - PACF"
)

par(mfrow = c(1, 1))


# Monthly dummies capture deterministic seasonality #
# while SAR(1) accounts for stochastic seasonal persistence #

make_dummies <- function(series) {
  m <- factor(cycle(series), levels = 1:12)
  model.matrix(~ m)[, -1, drop = FALSE]
}

X <- make_dummies(mariacuriae.ts)

model_A <- arima(
  mariacuriae.ts,
  order = c(0, 0, 0),
  xreg = X,
  method = "ML"
)

model_B <- arima(
  mariacuriae.ts,
  order = c(0, 0, 0),
  seasonal = list(
    order = c(1, 0, 0),
    period = 12
  ),
  xreg = X,
  method = "ML"
)

print(AIC(model_A, model_B))
print(BIC(model_A, model_B))
print(model_B)


# Residual diagnostics #

res_B <- residuals(model_B)

par(mfrow = c(1, 2))

acf(
  as.numeric(res_B),
  lag.max = 48,
  main = "Residual ACF"
)

pacf(
  as.numeric(res_B),
  lag.max = 48,
  main = "Residual PACF"
)

par(mfrow = c(1, 1))

print(
  Box.test(
    res_B,
    lag = 36,
    type = "Ljung-Box",
    fitdf = 1
  )
)


# Observed and fitted values #

fitted_B <- mariacuriae.ts - res_B

plot(
  mariacuriae.ts,
  type = "o",
  col = "black",
  lwd = 1.5,
  pch = 16,
  cex = 0.4,
  xlab = "Date",
  ylab = "Google Trends",
  main = "Observed vs Fitted - Seasonal Dummies + SAR(1)"
)

lines(
  fitted_B,
  type = "o",
  col = "red",
  lwd = 1.5,
  pch = 16,
  cex = 0.4
)

legend(
  "topleft",
  legend = c("Observed", "Fitted"),
  col = c("black", "red"),
  lty = 1,
  pch = 16,
  bty = "n"
)


# December peaks #
idx_dec <- cycle(mariacuriae.ts) == 12

december <- data.frame(
  Year = floor(time(mariacuriae.ts)[idx_dec]),
  Observed = as.numeric(mariacuriae.ts)[idx_dec],
  Fitted = as.numeric(fitted_B)[idx_dec]
)

december$Error <- december$Observed - december$Fitted

print(december)

lowess_dec <- lowess(
  december$Year,
  december$Observed,
  f = 0.4
)

plot(
  december$Year,
  december$Observed,
  type = "o",
  col = "black",
  lwd = 1.5,
  pch = 16,
  cex = 0.7,
  ylim = range(
    december$Observed,
    december$Fitted,
    lowess_dec$y
  ),
  xlab = "Year",
  ylab = "Google Trends",
  main = "December Peaks"
)

lines(
  december$Year,
  december$Fitted,
  type = "o",
  col = "red",
  lwd = 1.5,
  pch = 16,
  cex = 0.7
)

lines(
  lowess_dec,
  col = "blue",
  lwd = 2,
  lty = 2
)

legend(
  "topleft",
  legend = c("Observed", "Fitted", "LOWESS"),
  col = c("black", "red", "blue"),
  lty = c(1, 1, 2),
  pch = c(16, 16, NA),
  lwd = c(1.5, 1.5, 2),
  bty = "n"
)


# November and December are forecast without using additional observations #

future <- ts(
  rep(NA_real_, 2),
  start = c(2026, 11),
  frequency = 12
)

X_future <- make_dummies(future)

fc <- predict(
  model_B,
  n.ahead = 2,
  newxreg = X_future
)

pred <- ts(
  as.numeric(fc$pred),
  start = c(2026, 11),
  frequency = 12
)

lower <- pred - 1.96 * fc$se
upper <- pred + 1.96 * fc$se

forecast_dec <- as.numeric(pred[2])


# Forecast visualization #

observed_plot <- window(
  mariacuriae.ts,
  start = c(2005, 1)
)

fitted_plot <- window(
  fitted_B,
  start = c(2005, 1)
)

forecast_line <- ts(
  c(tail(as.numeric(mariacuriae.ts), 1), as.numeric(pred)),
  start = c(2026, 10),
  frequency = 12
)

plot(
  observed_plot,
  type = "o",
  col = "black",
  lwd = 1.5,
  pch = 16,
  cex = 0.4,
  xlim = c(2005, 2027),
  ylim = range(observed_plot, fitted_plot, lower, upper),
  xlab = "Date",
  ylab = "Google Trends",
  main = "Mariah Carey - December 2026 Forecast"
)

lines(
  fitted_plot,
  type = "o",
  col = "blue",
  lwd = 1.5,
  pch = 16,
  cex = 0.4
)

lines(
  forecast_line,
  type = "o",
  col = "red",
  lwd = 2,
  pch = 16,
  cex = 0.7
)

lines(lower, col = "red", lty = 2, lwd = 1.5)
lines(upper, col = "red", lty = 2, lwd = 1.5)

abline(
  v = 2026 + 9 / 12,
  col = "gray40",
  lty = 3
)

legend(
  "topleft",
  legend = c("Observed", "Fitted", "Forecast", "95% PI"),
  col = c("black", "blue", "red", "red"),
  lty = c(1, 1, 1, 2),
  pch = c(16, 16, 16, NA),
  lwd = c(1.5, 1.5, 2, 1.5),
  bty = "n"
)


# Final forecast December 2026 --> 38.18 #

cat("\n=================================\n")
cat("DECEMBER 2026 FORECAST\n")
cat("=================================\n")
cat("Point forecast:", round(forecast_dec, 2), "\n")
cat("95% Prediction Interval:",
    round(lower[2], 2), "-",
    round(upper[2], 2), "\n")
cat("=================================\n")