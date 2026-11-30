# ==============================================================================
# Stock Price Time Series Analysis & ARIMA Modeling (Tehran Stock Exchange)
# Stocks: Foolad (Mobarakeh Steel), Minoo (Food Industries), Mellat (Bank Mellat)
# ==============================================================================

# 1. Load Required Libraries
required_packages <- c("moments", "tseries", "forecast")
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
    file.path("stock-price-arima", "data", filename)
  )
  for (p in candidates) {
    if (file.exists(p)) return(p)
  }
  stop(paste("Data file not found:", filename))
}

# 2. Load & Clean Datasets
fix_columns <- function(df) {
  df$Date <- as.Date(df$date, format = "%m/%d/%Y")
  df$Close <- as.numeric(df$adjClose)
  df <- df[order(df$Date), ]
  return(df)
}

stock1 <- fix_columns(read.csv(resolve_data_path("foolad.csv"), header = TRUE))
stock2 <- fix_columns(read.csv(resolve_data_path("minoo.csv"), header = TRUE))
stock3 <- fix_columns(read.csv(resolve_data_path("mellat.csv"), header = TRUE))

# Plot Original Time Series
par(mfrow = c(3, 1), mar = c(4, 4, 2, 1))
plot(stock1$Date, stock1$Close, type = "l", col = "blue",
     main = "Foolad Adjusted Close Price", xlab = "Date", ylab = "Price")
plot(stock2$Date, stock2$Close, type = "l", col = "red",
     main = "Minoo Adjusted Close Price", xlab = "Date", ylab = "Price")
plot(stock3$Date, stock3$Close, type = "l", col = "darkgreen",
     main = "Mellat Adjusted Close Price", xlab = "Date", ylab = "Price")
par(mfrow = c(1, 1))

# 3. Descriptive Statistics & Data Quality Checks
get_descriptive_stats <- function(df, name) {
  data.frame(
    Stock    = name,
    Obs      = nrow(df),
    Mean     = round(mean(df$Close, na.rm = TRUE), 3),
    Variance = round(var(df$Close, na.rm = TRUE), 2),
    SD_Risk  = round(sd(df$Close, na.rm = TRUE), 3),
    Min      = min(df$Close, na.rm = TRUE),
    Max      = max(df$Close, na.rm = TRUE),
    Skewness = round(skewness(df$Close, na.rm = TRUE), 4),
    Kurtosis = round(kurtosis(df$Close, na.rm = TRUE), 4)
  )
}

summary_table <- rbind(
  get_descriptive_stats(stock1, "Foolad"),
  get_descriptive_stats(stock2, "Minoo"),
  get_descriptive_stats(stock3, "Mellat")
)
cat("\n--- Descriptive Statistics ---\n")
print(summary_table)

check_data_quality <- function(df, name) {
  na_count <- sum(is.na(df$Close))
  dup_count <- sum(duplicated(df$Date))
  all_dates <- seq(min(df$Date, na.rm = TRUE), max(df$Date, na.rm = TRUE), by = "day")
  market_gaps <- length(all_dates) - length(unique(df$Date))

  cat("\n--- Data Quality Report:", name, "---\n")
  cat("Missing Values (NA/NaN):", na_count, "\n")
  cat("Duplicated Dates:", dup_count, "\n")
  cat("Market Closure Days (Gaps):", market_gaps, "\n")
}

check_data_quality(stock1, "Foolad")
check_data_quality(stock2, "Minoo")
check_data_quality(stock3, "Mellat")

# Price Distributions
par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))
hist(stock1$Close, col = "lightblue", main = "Foolad Distribution", xlab = "Price", prob = TRUE)
lines(density(stock1$Close, na.rm = TRUE), col = "darkblue", lwd = 2)

hist(stock2$Close, col = "pink", main = "Minoo Distribution", xlab = "Price", prob = TRUE)
lines(density(stock2$Close, na.rm = TRUE), col = "darkred", lwd = 2)

hist(stock3$Close, col = "lightgreen", main = "Mellat Distribution", xlab = "Price", prob = TRUE)
lines(density(stock3$Close, na.rm = TRUE), col = "darkgreen", lwd = 2)
par(mfrow = c(1, 1))

# 4. Stationarity Testing (ADF) & First-Order Differencing
run_adf_analysis <- function(series, label) {
  cat("\n=========================================\n")
  cat("ADF Test:", label, "\n")
  cat("=========================================\n")
  res <- adf.test(na.omit(series), alternative = "stationary")
  print(res)
  if (res$p.value < 0.05) {
    cat("Conclusion: Stationary (p < 0.05)\n")
  } else {
    cat("Conclusion: Non-Stationary (p >= 0.05)\n")
  }
}

run_adf_analysis(stock1$Close, "Foolad (Original)")
run_adf_analysis(stock2$Close, "Minoo (Original)")
run_adf_analysis(stock3$Close, "Mellat (Original)")

stock1$Diff_Close <- c(NA, diff(stock1$Close))
stock2$Diff_Close <- c(NA, diff(stock2$Close))
stock3$Diff_Close <- c(NA, diff(stock3$Close))

run_adf_analysis(stock1$Diff_Close, "Foolad (1st Difference)")
run_adf_analysis(stock2$Diff_Close, "Minoo (1st Difference)")
run_adf_analysis(stock3$Diff_Close, "Mellat (1st Difference)")

# 5. ACF & PACF Analysis (Original vs Differenced)
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))
acf(na.omit(stock1$Diff_Close), lag.max = 30, main = "Foolad: Differenced ACF", col = "blue")
pacf(na.omit(stock1$Diff_Close), lag.max = 30, main = "Foolad: Differenced PACF", col = "blue")

acf(na.omit(stock2$Diff_Close), lag.max = 30, main = "Minoo: Differenced ACF", col = "red")
pacf(na.omit(stock2$Diff_Close), lag.max = 30, main = "Minoo: Differenced PACF", col = "red")

acf(na.omit(stock3$Diff_Close), lag.max = 30, main = "Mellat: Differenced ACF", col = "darkgreen")
pacf(na.omit(stock3$Diff_Close), lag.max = 30, main = "Mellat: Differenced PACF", col = "darkgreen")
par(mfrow = c(1, 1))

# 6. Candidate ARIMA Model Selection (AIC & Parameter Significance)
fit_arima_models <- function(series_data, stock_name) {
  cat("\n==================================================\n")
  cat("ARIMA Model Selection:", stock_name, "\n")
  cat("==================================================\n")

  model1 <- forecast::Arima(series_data, order = c(0, 1, 1))
  model2 <- forecast::Arima(series_data, order = c(0, 1, 2))
  model3 <- forecast::Arima(series_data, order = c(1, 1, 1))

  cat("  ARIMA(0,1,1) AIC:", round(model1$aic, 2), "\n")
  cat("  ARIMA(0,1,2) AIC:", round(model2$aic, 2), "\n")
  cat("  ARIMA(1,1,1) AIC:", round(model3$aic, 2), "\n")

  aics <- c(model1$aic, model2$aic, model3$aic)
  models_list <- list(model1, model2, model3)
  model_names <- c("ARIMA(0,1,1)", "ARIMA(0,1,2)", "ARIMA(1,1,1)")
  best_idx <- which.min(aics)
  best_model <- models_list[[best_idx]]

  cat(">>> Best Model by AIC:", model_names[best_idx], "\n\n")

  coefs <- best_model$coef
  ses <- sqrt(diag(best_model$var.coef))
  z_vals <- coefs / ses
  p_vals <- 2 * (1 - pnorm(abs(z_vals)))
  print(data.frame(Coefficient = coefs, Std_Error = ses, Z_Value = z_vals, P_Value = p_vals))

  return(best_model)
}

fit_arima_models(stock1$Close, "Foolad")
fit_arima_models(stock2$Close, "Minoo")
fit_arima_models(stock3$Close, "Mellat")

# 7. Residual Diagnostics (Ljung-Box Test & Plots)
model_foolad <- Arima(stock1$Close, order = c(0, 1, 1))
checkresiduals(model_foolad)

model_minoo <- Arima(stock2$Close, order = c(0, 1, 2))
checkresiduals(model_minoo)

# Parsimonious ARIMA(0,1,1) chosen for Mellat due to insignificant MA(2) term
model_mellat <- Arima(stock3$Close, order = c(0, 1, 1))
checkresiduals(model_mellat)

# 8. Out-of-Sample Evaluation (80/20 Train/Test Split) & 250-Day Forecast
evaluate_and_forecast <- function(series_data, order_vec, stock_name, h_future = 250) {
  n <- length(series_data)
  train_size <- floor(0.8 * n)
  train_data <- series_data[1:train_size]
  test_data  <- series_data[(train_size + 1):n]

  fit_train <- Arima(train_data, order = order_vec)
  fc_test   <- forecast(fit_train, h = length(test_data))

  cat("\n--- Forecast Accuracy (80/20 Split):", stock_name, "---\n")
  print(accuracy(fc_test, test_data))

  fit_full  <- Arima(series_data, order = order_vec)
  fc_future <- forecast(fit_full, h = h_future)
  plot(fc_future, main = paste(stock_name, "250-Day ARIMA Forecast"), xlab = "Time", ylab = "Price")
}

evaluate_and_forecast(stock1$Close, c(0, 1, 1), "Foolad")
evaluate_and_forecast(stock2$Close, c(0, 1, 2), "Minoo")
evaluate_and_forecast(stock3$Close, c(0, 1, 1), "Mellat")
