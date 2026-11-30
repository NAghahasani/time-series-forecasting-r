# ==============================================================================
# Monthly Real Estate Sales Time Series Analysis & SARIMA Forecasting (1990-2019)
# ==============================================================================

# 1. Load Required Libraries
required_packages <- c("aTSA", "forecast")
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Helper to resolve data path whether run from repo root or subfolder
resolve_data_path <- function(filename) {
  candidates <- c(
    file.path("data", filename),
    file.path("real-estate-sarima", "data", filename)
  )
  for (p in candidates) {
    if (file.exists(p)) return(p)
  }
  stop(paste("Data file not found:", filename))
}

# 2. Load Data & Create Monthly Time Series
data <- read.csv(resolve_data_path("RealState.csv"), header = TRUE)
str(data)
summary(data)

real_estate_ts <- ts(data$Value, start = c(1990, 1), frequency = 12)

plot(real_estate_ts,
     main = "Monthly Real Estate Sales (1990-2019)",
     ylab = "Sales Value", xlab = "Time",
     col = "blue", lwd = 1.5)

# 3. Descriptive Statistics, Data Quality & Outlier Inspection
cat("\n--- Descriptive Statistics ---\n")
cat("Mean:              ", mean(data$Value), "\n")
cat("Variance:          ", var(data$Value), "\n")
cat("Standard Deviation:", sd(data$Value), "\n")
cat("Missing Values:    ", sum(is.na(data$Value)), "\n")
cat("Duplicate Dates:   ", sum(duplicated(data$Date)), "\n")

boxplot(data$Value, main = "Boxplot of Real Estate Sales",
        ylab = "Sales Value", col = "orange")

# 4. Stationarity Check (ADF & Phillips-Perron Tests)
cat("\n--- ADF Test on Original Series ---\n")
aTSA::adf.test(real_estate_ts)

cat("\n--- Phillips-Perron Test on Original Series ---\n")
aTSA::stationary.test(real_estate_ts, method = "pp")

# Classical Additive Decomposition
decomp_result <- decompose(real_estate_ts, type = "additive")
plot(decomp_result)

# 5. Regular Differencing (d = 1) & Seasonal Differencing (D = 1, s = 12)
diff_ts <- diff(real_estate_ts)
plot(diff_ts, main = "First-Differenced Real Estate Sales (d = 1)",
     ylab = "Differenced Value", xlab = "Time", col = "darkgreen", lwd = 1.5)
abline(h = 0, col = "red", lty = 2)

seasonal_diff <- diff(diff_ts, lag = 12)
plot(seasonal_diff, main = "Fully Differenced Series (d = 1, D = 1, s = 12)",
     ylab = "Value", xlab = "Time", col = "purple", lwd = 1.5)
abline(h = 0, col = "red", lty = 2)

cat("\n--- Stationarity Tests on Fully Differenced Series ---\n")
aTSA::adf.test(seasonal_diff)
aTSA::stationary.test(seasonal_diff, method = "pp")

# 6. ACF & PACF Analysis (up to 36 lags = 3 seasonal cycles)
par(mfrow = c(1, 2))
acf(as.vector(seasonal_diff), lag.max = 36, main = "ACF of Differenced Series")
pacf(as.vector(seasonal_diff), lag.max = 36, main = "PACF of Differenced Series")
par(mfrow = c(1, 1))

# 7. SARIMA Model Identification & Selection (AIC / BIC)
model_1 <- forecast::Arima(real_estate_ts, order = c(0, 1, 1), seasonal = c(1, 1, 0))
model_2 <- forecast::Arima(real_estate_ts, order = c(0, 1, 1), seasonal = c(0, 1, 1))
model_3 <- forecast::Arima(real_estate_ts, order = c(0, 1, 1), seasonal = c(1, 1, 1))
model_auto <- forecast::auto.arima(real_estate_ts, d = 1, D = 1,
                                   stepwise = FALSE, approximation = FALSE)

cat("\n--- AIC Comparison ---\n")
print(AIC(model_1, model_2, model_3, model_auto))

cat("\n--- BIC Comparison ---\n")
print(BIC(model_1, model_2, model_3, model_auto))

cat("\n--- Selected Model Summary: SARIMA(0,1,1)(0,1,1)[12] ---\n")
print(summary(model_2))

# 8. Residual Diagnostics (White Noise Verification)
residuals_model <- residuals(model_2)
par(mfrow = c(2, 1))
plot(residuals_model, main = "Time Series Plot of Residuals",
     ylab = "Residuals", col = "darkblue")
abline(h = 0, col = "red", lwd = 2, lty = 2)
acf(as.vector(residuals_model), lag.max = 36, main = "ACF of Residuals")
par(mfrow = c(1, 1))

cat("\n--- Ljung-Box Residual Test (lag = 24) ---\n")
print(Box.test(residuals_model, lag = 24, type = "Ljung-Box"))

# 9. Out-of-Sample Forecasting & Evaluation (6-Month Holdout)
n_total  <- length(real_estate_ts)
train_ts <- subset(real_estate_ts, end = n_total - 6)
test_ts  <- subset(real_estate_ts, start = n_total - 5)

model_train <- forecast::Arima(train_ts, order = c(0, 1, 1), seasonal = c(0, 1, 1))
forecast_6m <- forecast::forecast(model_train, h = 6, level = c(80, 95))

plot(forecast_6m, main = "6-Month Forecast vs Actual Real Estate Sales",
     ylab = "Real Estate Value", xlab = "Time", fcol = "blue", shaded = TRUE)
lines(test_ts, col = "red", lwd = 2)
legend("topleft",
       legend = c("Training Data", "Forecast", "Actual Test Data"),
       col = c("black", "blue", "red"), lty = 1, lwd = c(1, 2, 2))

cat("\n--- Forecast Accuracy Metrics ---\n")
print(forecast::accuracy(forecast_6m, test_ts))
