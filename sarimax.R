# ============================================================================
# Swiss Health Insurance Entry Forecasting
# Models: SARIMAX, DLM State Space, Bayesian Stan
# ============================================================================

library(tidyverse)
library(tsibble)
library(feasts)
library(fable)
library(fabletools)
library(lubridate)

set.seed(42)

# ============================================================================
# 1. GENERATE REALISTIC SYNTHETIC DATA (2016-2025)
# ============================================================================

generate_insurance_data <- function(start_year = 2016, end_year = 2025) {
  
  n_months <- (end_year - start_year + 1) * 12
  dates <- seq(as.Date(paste0(start_year, "-01-01")), 
               by = "month", 
               length.out = n_months)
  
  # Initialize containers
  entries <- numeric(n_months)
  own_premium_change <- numeric(n_months)
  market_premium_change <- numeric(n_months)
  immigration <- numeric(n_months)
  
  # Pool depletion state (starts at 1.0 = full pool of switchers)
  pool_state <- 1.0
  
  # Annual dynamics
  for (year_idx in 1:(end_year - start_year + 1)) {
    year <- start_year + year_idx - 1
    
    # Annual premium changes (announced in October, effective next January)
    own_premium_annual <- runif(1, 2, 7)      # 2-7% increase
    market_premium_annual <- runif(1, 2.5, 6.5)  # Market slightly different
    
    # Monthly loop within year
    for (month in 1:12) {
      idx <- (year_idx - 1) * 12 + month
      
      # Immigration (seasonal + noise)
      immigration[idx] <- 8000 + 2000 * sin(2 * pi * month / 12) + 
        rnorm(1, 0, 500)
      
      # Premium changes (only relevant in Q4 for switching decisions)
      if (month >= 10) {
        own_premium_change[idx] <- own_premium_annual
        market_premium_change[idx] <- market_premium_annual
      } else {
        own_premium_change[idx] <- 0
        market_premium_change[idx] <- 0
      }
      
      # Base seasonal pattern
      if (month <= 9) {
        # Normal months: few hundred to few thousand
        base_entries <- runif(1, 500, 2500)
      } else if (month == 10) {
        # October: ramping up (10-15k)
        base_entries <- runif(1, 10000, 15000)
      } else if (month == 11) {
        # November: high (25-35k)
        base_entries <- runif(1, 25000, 35000)
      } else {
        # December: peak (40-80k depending on pool and premiums)
        base_entries <- runif(1, 40000, 80000)
      }
      
      # Pool depletion effect (reduces Q4 entries)
      if (month >= 10) {
        pool_multiplier <- pool_state
      } else {
        pool_multiplier <- 1.0
      }
      
      # Premium differential effect (if you're cheaper than market, more entries)
      # Only matters in Q4
      if (month >= 10) {
        premium_diff <- market_premium_annual - own_premium_annual
        premium_effect <- 1 + premium_diff * 0.15  # 15% sensitivity
      } else {
        premium_effect <- 1.0
      }
      
      # Calculate entries
      entries[idx] <- base_entries * pool_multiplier * premium_effect +
        rnorm(1, 0, base_entries * 0.1)
      
      entries[idx] <- max(entries[idx], 100)  # Floor at 100
      
      # Update pool state
      if (month >= 10) {
        # Q4 switching depletes the pool
        depletion <- entries[idx] / 150000  # Normalize by max annual entries
        pool_state <- pool_state - depletion * 0.3
        pool_state <- max(pool_state, 0.4)  # Never fully depletes
      } else {
        # Pool regenerates slowly during off-season
        pool_state <- pool_state + 0.03
        pool_state <- min(pool_state, 1.0)
      }
    }
  }
  
  # Create tsibble
  df <- tibble(
    date = dates,
    month = yearmonth(dates),
    entries = round(entries),
    own_premium_change = own_premium_change,
    market_premium_change = market_premium_change,
    immigration = round(immigration)
  ) %>%
    as_tsibble(index = month)
  
  return(df)
}

# Generate data
cat("=== GENERATING SYNTHETIC DATA (2016-2025) ===\n\n")
insurance_data <- generate_insurance_data(2016, 2025)
insurance_data <- insurance_data_with_rank

# create enriched insurance data

# Summary statistics
annual_summary <- insurance_data %>%
  mutate(year = year(month)) %>%
  group_by(year) %>%
  summarise(
    total_entries = sum(entries),
    q4_entries = sum(entries[month(month) >= 10]),
    q4_share = q4_entries / total_entries
  )
annual_summary

# Visualize
p1 <- insurance_data %>%
  autoplot(entries) +
  labs(title = "Swiss Health Insurance Entries (2016-2025)",
       subtitle = "Note the strong Q4 peaks and year-to-year variation",
       y = "Monthly Entries", x = "Date") +
  theme_minimal() +
  theme(text = element_text(size = 12))

p1

# Monthly distribution
p2 <- insurance_data %>%
  mutate(month_num = month(month)) %>%
  ggplot(aes(x = factor(month_num), y = entries)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  scale_x_discrete(labels = month.abb) +
  labs(title = "Entries by Month (All Years)",
       subtitle = "Clear Q4 seasonality pattern",
       x = "Month", y = "Entries") +
  theme_minimal() +
  theme(text = element_text(size = 12))

p2

# ============================================================================
# 2. FEATURE ENGINEERING
# ============================================================================

cat("\n\n=== FEATURE ENGINEERING ===\n\n")

insurance_enriched <- insurance_data %>%
  mutate(
    # Lagged entries (same month last year)
    entries_lag12 = lag(entries, 12),
    
    # Rolling average entries (pool depletion proxy)
    entries_ma12 = slider::slide_dbl(entries, mean, .before = 11, .complete = TRUE),
    
    # Cumulative Q4 entries in past year
    entries_q4_last_year = lag(
      slider::slide_dbl(
        entries * (month(month) >= 10),
        sum,
        .before = 11,
        .complete = TRUE
      ),
      12
    ),
    
    
    
    # Premium differential (you vs market)
    premium_diff = market_premium_change - own_premium_change,
    
    # Month indicators
    month_num = month(month),
    is_q4 = month(month) >= 10,
    
    # Year indicators for trend
    year = year(month),
    time_index = row_number()
  )

# Remove rows with NAs from lagged features
insurance_clean <- insurance_enriched %>%
  filter(!is.na(entries_lag12), !is.na(entries_ma12))


# ============================================================================
# 3. TRAIN/TEST SPLIT
# ============================================================================

cat("\n=== TRAIN/TEST SPLIT ===\n\n")

# Hold out 2024-2025 for testing (24 months)
# Make sure test data has all exogenous variables available
train_data <- insurance_clean %>% filter(year < 2024)
test_data <- insurance_clean %>% filter(year >= 2024)

# Verify test data has required columns
required_cols <- c("entries", "own_premium_change", "market_premium_change", 
                   "entries_ma12", "immigration", "premium_diff")
missing_cols <- setdiff(required_cols, names(test_data))
if (length(missing_cols) > 0) {
  stop("Test data missing columns: ", paste(missing_cols, collapse = ", "))
}

# ============================================================================
# 4. EXPLORATORY ANALYSIS
# ============================================================================

cat("=== EXPLORATORY ANALYSIS ===\n\n")

# STL Decomposition
dcmp <- train_data %>%
  model(stl = STL(entries ~ season(window = "periodic")))

p3 <- components(dcmp) %>%
  autoplot() +
  labs(title = "STL Decomposition of Training Data") +
  theme_minimal()
p3

# ACF/PACF
train_data %>%
  gg_tsdisplay(entries, plot_type = "partial") +
  labs(title = "ACF and PACF of Entries")

# Seasonal subseries plot
p4 <- train_data %>%
  gg_subseries(entries) +
  labs(title = "Seasonal Subseries Plot",
       subtitle = "Each panel shows one month across all years") +
  theme_minimal()

p4

cat("\n=== DATA GENERATION COMPLETE ===\n\n")

# ============================================================================
# 5. SARIMAX MODELS
# ============================================================================
models <- train_data %>%
  model(
    # Baseline: Let auto.arima find stable parameters
    sarima_baseline = ARIMA(entries),
    
    # Auto ARIMA: same as baseline but different name
    auto_sarima = ARIMA(entries),
    
    # SARIMAX with exogenous - let it find ARIMA orders
    sarimax_premium = ARIMA(
      entries ~ own_premium_change + market_premium_change
    ),
    
    sarimax_weighted = ARIMA(
      entries ~ own_premium_change + market_premium_change + entries_ma12 + entries_q4_weighted
    ),
    
    sarimax_depletion = ARIMA(
      entries ~ own_premium_change + market_premium_change + entries_ma12
    ),
    
    sarimax_full = ARIMA(
      entries ~ own_premium_change + market_premium_change + 
        entries_ma12 + immigration
    ),
    
    # If you want to try manual specification, use stable parameters
    # Based on what auto.arima chose:
    #sarima_manual = ARIMA(entries ~ pdq(1,1,1) + PDQ(0,1,1))  # with differencing
  )

# Fit multiple model specifications
# models <- train_data %>%
#   model(
#     # Baseline: Pure SARIMA (no exogenous variables, no constant)
#     sarima_baseline = ARIMA(entries ~ 0 + pdq(1,0,1) + PDQ(1,0,1)),
#     
#     # Auto ARIMA: Let algorithm find best specification
#     auto_sarima = ARIMA(entries),
#     
#     # SARIMAX: Add premium variables (no constant due to exogenous regressors)
#     sarimax_premium = ARIMA(
#       entries ~ 0 +  own_premium_change + market_premium_change + 
#         pdq(1,0,1) + PDQ(1,0,1)
#     ),
#     
#     # SARIMAX: Add premium + depletion
#     sarimax_depletion = ARIMA(
#       entries ~ 0 +  own_premium_change + market_premium_change + entries_ma12 +
#         pdq(1,0,1) + PDQ(1,0,1)
#     ),
#     
#     # sarimax_dep_enh = ARIMA(
#     #   entries ~ 0 +  own_premium_change + market_premium_change + entries_q4_weighted +
#     #     pdq(1,0,1) + PDQ(1,0,1)
#     # ),
#     
#     # SARIMAX: Full model with all exogenous variables
#     sarimax_full = ARIMA(
#       entries ~ 0 + own_premium_change + market_premium_change + 
#         entries_ma12 + immigration +
#         pdq(1,0,1) + PDQ(1,0,1)
#     ),
#     
#     # Auto SARIMAX: Let algorithm find best spec with exogenous
#     # auto_sarimax = ARIMA(
#     #   entries ~ 0 + own_premium_change + market_premium_change + 
#     #     entries_ma12 + entries_q4_weighted + immigration
#     # )
#   )

# Model comparison on training data
cat("Model fit statistics (training data):\n")
glance_results <- glance(models) %>%
  arrange(AICc)
print(glance_results)

cat("\n\nBest model by AICc:", glance_results$.model[1], "\n\n")

# Report coefficients for full model
cat("Coefficient estimates (sarimax_full):\n")
full_model <- models %>% select(sarimax_full)
print(tidy(full_model))

cat("\n")

# ============================================================================
# 6. FORECASTING AND EVALUATION
# ============================================================================

cat("=== GENERATING FORECASTS ===\n\n")

# Generate forecasts for test period
forecasts <- models %>%
  forecast(new_data = test_data)

# Calculate accuracy metrics
accuracy_results <- accuracy(forecasts, test_data) %>%
  arrange(RMSE) %>%
  select(.model, RMSE, MAE, MAPE, MASE)

cat("Test set accuracy:\n")
print(accuracy_results)

cat("\n\nBest model by RMSE:", accuracy_results$.model[1], "\n")
cat("Best model by MAPE:", 
    accuracy_results$.model[which.min(accuracy_results$MAPE)], "\n\n")

# Visualize forecasts for best models (top 3 by RMSE)
best_models <- accuracy_results$.model[1:min(3, nrow(accuracy_results))]

p5 <- forecasts %>%
  filter(.model %in% best_models) %>%
  autoplot(
    insurance_clean %>% filter(year >= 2022),
    level = 95
  ) +
  facet_wrap(~.model, ncol = 1) +
  labs(
    title = "Top 3 SARIMAX Models - Forecasts vs Actuals",
    subtitle = "Training: 2016-2023, Test: 2024-2025",
    y = "Entries", 
    x = "Date"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(p5)

# Detailed view of best model
best_model_name <- accuracy_results$.model[1]

p6 <- forecasts %>%
  filter(.model == best_model_name) %>%
  autoplot(
    insurance_clean %>% filter(year >= 2023),
    level = c(80, 95)
  ) +
  labs(
    title = paste("Best Model:", best_model_name),
    subtitle = "80% and 95% prediction intervals",
    y = "Entries",
    x = "Date"
  ) +
  theme_minimal()

print(p6)

# Residual diagnostics for best model
cat("\n=== RESIDUAL DIAGNOSTICS (Best Model) ===\n\n")

best_fit <- models %>% select(all_of(best_model_name))

# Residual plot
p7 <- best_fit %>%
  gg_tsresiduals() +
  labs(title = paste("Residual Diagnostics:", best_model_name))

print(p7)

# Ljung-Box test
augment_results <- augment(best_fit)
cat("\nLjung-Box test for residual autocorrelation:\n")
lb_test <- augment_results %>%
  features(.innov, ljung_box, lag = 24)
print(lb_test)

if (lb_test$lb_pvalue > 0.05) {
  cat("✓ No significant autocorrelation in residuals (p > 0.05)\n")
} else {
  cat("⚠ Significant autocorrelation detected (p < 0.05)\n")
}

# ============================================================================
# 7. FORECAST BREAKDOWN BY MONTH
# ============================================================================

cat("\n\n=== FORECAST ACCURACY BY MONTH ===\n\n")

# Extract forecasts and actuals
forecast_comparison <- forecasts %>%
  filter(.model == best_model_name) %>%
  as_tibble() %>%
  mutate(
    actual = test_data$entries,
    error = .mean - actual,
    abs_error = abs(error),
    pct_error = abs(error / actual) * 100,
    month_num = month(month),
    month_name = month.abb[month_num]
  )

# Monthly accuracy
monthly_accuracy <- forecast_comparison %>%
  group_by(month_name, month_num) %>%
  summarise(
    n = n(),
    mean_actual = mean(actual),
    mean_forecast = mean(.mean),
    rmse = sqrt(mean(error^2)),
    mae = mean(abs_error),
    mape = mean(pct_error),
    .groups = "drop"
  ) %>%
  arrange(month_num)

cat("Accuracy by calendar month:\n")
print(monthly_accuracy)

# Visualize monthly performance
p8 <- ggplot(monthly_accuracy, aes(x = factor(month_num), y = mape)) +
  geom_col(aes(fill = month_num >= 10), show.legend = FALSE) +
  scale_x_discrete(labels = month.abb) +
  scale_fill_manual(values = c("steelblue", "darkred")) +
  labs(
    title = "MAPE by Month",
    subtitle = "Q4 months highlighted in red",
    x = "Month",
    y = "MAPE (%)"
  ) +
  theme_minimal()

print(p8)

# Q4 vs non-Q4 accuracy
q4_accuracy <- forecast_comparison %>%
  mutate(period = if_else(month_num >= 10, "Q4", "Jan-Sep")) %>%
  group_by(period) %>%
  summarise(
    n = n(),
    rmse = sqrt(mean(error^2)),
    mae = mean(abs_error),
    mape = mean(pct_error),
    .groups = "drop"
  )

cat("\n\nAccuracy by period:\n")
print(q4_accuracy)

# ============================================================================
# 8. TIME SERIES CROSS-VALIDATION
# ============================================================================


# Cross-validation with expanding window
# Start with 4 years of data, step forward 6 months at a time
cv_results <- train_data %>%
  stretch_tsibble(.init = 48, .step = 6) %>%  # 48 months = 4 years
  model(
    sarima_baseline = ARIMA(entries ~ 0 + pdq(1,0,1) + PDQ(1,0,1)),
    auto_sarima = ARIMA(entries),
    sarimax_full = ARIMA(
      entries ~ own_premium_change + market_premium_change + 
        entries_ma12 + immigration +
        pdq(1,0,1) + PDQ(1,0,1)
    )
  ) %>%
  forecast(h = 12) %>%  # Forecast 12 months ahead
  accuracy(train_data) %>%
  group_by(.model) %>%
  summarise(
    n_folds = n(),
    mean_rmse = mean(RMSE),
    sd_rmse = sd(RMSE),
    mean_mape = mean(MAPE),
    .groups = "drop"
  ) %>%
  arrange(mean_rmse)


print(cv_results)

