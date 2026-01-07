# 1. Check what changed in your data
cat("Original insurance_data rows:", nrow(insurance_data), "\n")
cat("After enrichment:", nrow(insurance_enriched), "\n")
cat("After cleaning (insurance_clean):", nrow(insurance_clean), "\n")
cat("Training data:", nrow(train_data), "\n\n")

cat("Training period:", as.character(min(train_data$month)), 
    "to", as.character(max(train_data$month)), "\n")

# 2. Forecast and plot all models
forecasts <- models %>%
  forecast(new_data = test_data)

# 3. Plot all forecasts together
p_all <- forecasts %>%
  autoplot(
    insurance_clean %>% filter(year >= 2022),
    level = 95
  ) +
  facet_wrap(~.model, ncol = 1) +
  labs(
    title = "All SARIMAX Models - Forecasts vs Actuals",
    subtitle = "Training: 2017-2023, Test: 2024-2025",
    y = "Entries", 
    x = "Date"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(p_all)

# 4. Compare accuracy
accuracy_results <- accuracy(forecasts, test_data) %>%
  arrange(RMSE) %>%
  select(.model, RMSE, MAE, MAPE, MASE)

print(accuracy_results)
