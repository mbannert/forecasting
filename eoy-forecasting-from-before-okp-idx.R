# ============================================================================
# END-OF-YEAR FORECAST EVALUATION (Q4 PREDICTION FROM EARLIER MONTHS)
# ============================================================================
# This assumes you've already run your data generation and SARIMAX sections
# and have: insurance_clean, train_data, test_data defined

cat("\n\n=== Q4 FORECAST ACCURACY BY FORECAST IN ===\n\n")
cat("Question: How well can we forecast Q4 entries from May, June, July, etc.?\n")
cat("Does accuracy improve as we get closer to Q4?\n\n")

# Debug: Check what data we have
cat("Data range in insurance_clean:", 
    as.character(min(insurance_clean$month)), "to", 
    as.character(max(insurance_clean$month)), "\n")
cat("Test years:", paste(unique(year(test_data$month)), collapse = ", "), "\n\n")

# Initialize results
q4_forecast_eval <- list()

# We'll evaluate Q4 forecasts for test years
test_years <- unique(year(test_data$month))

for (test_year in test_years) {
  cat(sprintf("Processing year %d...\n", test_year))
  
  # Q4 months we want to forecast
  q4_months <- yearmonth(paste0(test_year, c("-10", "-11", "-12")))
  
  # Check if we have actual data for these Q4 months
  q4_actuals <- insurance_clean %>%
    filter(month %in% q4_months)
  
  cat(sprintf("  Q4 months available: %d out of 3\n", nrow(q4_actuals)))
  
  if (nrow(q4_actuals) == 0) {
    cat("  Skipping - no Q4 data available\n\n")
    next
  }
  
  # Forecast ins: May through September of the same year
  forecast_ins <- yearmonth(paste0(test_year, c("-05", "-06", "-07", "-08", "-09")))
  
  
  for (i in seq_along(forecast_ins)){
    print(forecast_ins[i])
  }
  
  for (i in seq_along(forecast_ins)) {
    in_ym <- yearmonth(forecast_ins[i])
    # Use all data up to in
    data_up_to_in <- insurance_clean %>% 
      filter(month <= in_ym)
    
    cat(sprintf("    Data available: %d months (from %s to %s)\n", 
                nrow(data_up_to_in),
                as.character(min(data_up_to_in$month)),
                as.character(max(data_up_to_in$month))))
    
    # Need at least 24 months of history
    if (nrow(data_up_to_in) < 24) {
      cat("    Not enough history (need 24 months), skipping\n")
      next
    }
    
    # Get future data (from in to end of Q4)
    future_data <- insurance_clean %>%
      filter(month > in_ym, month <= max(q4_months))
    
    cat(sprintf("    Future periods to forecast: %d\n", nrow(future_data)))
    
    if (nrow(future_data) == 0) {
      cat("    No future data available, skipping\n")
      next
    }
    
    # Fit model on data available up to in
    tryCatch({
      model_at_in <- data_up_to_in %>%
        model(
          # sarimax = ARIMA(
          #   entries ~ 0 + own_premium_change + market_premium_change + 
          #     entries_ma12 + immigration +
          #     pdq(1,0,1) + PDQ(1,0,1)
          # ),
          sarimax_depletion = ARIMA(
            entries ~ own_premium_change + market_premium_change + entries_ma12
          )
        )
      
      # Generate forecast
      fc <- model_at_in %>%
        forecast(new_data = future_data)
      
      # Extract Q4 forecasts only
      fc_q4 <- fc %>%
        filter(month %in% q4_months) %>%
        as_tibble()
      
      if (nrow(fc_q4) > 0) {
        # Get actuals for Q4
        actuals_q4 <- insurance_clean %>%
          filter(month %in% q4_months) %>%
          select(month, actual = entries)
        
        # Combine and calculate errors
        comparison <- fc_q4 %>%
          select(month, forecast = .mean) %>%
          left_join(actuals_q4, by = "month") %>%
          filter(!is.na(actual)) %>%
          mutate(
            in_month = in_ym,
            in_label = format(in_ym, "%b %Y"),
            target_month = month,
            target_label = format(month, "%b %Y"),
            horizon = as.numeric(month - in_ym),
            error = forecast - actual,
            abs_error = abs(error),
            pct_error = abs(error / actual) * 100
          )
        
        if (nrow(comparison) > 0) {
          cat(sprintf("    ✓ Generated %d Q4 forecasts\n", nrow(comparison)))
          q4_forecast_eval[[length(q4_forecast_eval) + 1]] <- comparison
        }
      }
    }, error = function(e) {
      cat(sprintf("    Error: %s\n", e$message))
    })
  }
}

cat(sprintf("Total Q4 forecast evaluations: %d\n\n", length(q4_forecast_eval)))

# Check if we have any results
if (length(q4_forecast_eval) == 0) {
  cat("⚠ No Q4 forecasts could be evaluated.\n")
  cat("Possible reasons:\n")
  cat("- Test years don't have complete Q4 data\n")
  cat("- Forecast ins are outside available data range\n")
  cat("- Model fitting failed for all ins\n\n")
  cat("Skipping Q4 forecast analysis...\n")
} else {
  # Combine all evaluations
  q4_eval_df <- bind_rows(q4_forecast_eval)
  
  # Summary by forecast in month (across all years and target months)
  in_summary <- q4_eval_df %>%
    mutate(in_month_num = month(in_month)) %>%
    group_by(in_month_num, in_label = month.abb[in_month_num]) %>%
    summarise(
      n_forecasts = n(),
      mean_horizon = mean(horizon),
      rmse = sqrt(mean(error^2)),
      mae = mean(abs_error),
      mape = mean(pct_error),
      .groups = "drop"
    ) %>%
    arrange(in_month_num)
  
  cat("Q4 Forecast Accuracy by in Month:\n")
  cat("(How well can we forecast Q4 from different months earlier in the year?)\n\n")
  print(in_summary)
  
  # Summary by target month (Oct, Nov, Dec)
  target_summary <- q4_eval_df %>%
    mutate(
      target_month_num = month(target_month),
      target_label = month.abb[target_month_num]
    ) %>%
    group_by(target_month_num, target_label) %>%
    summarise(
      n_forecasts = n(),
      rmse = sqrt(mean(error^2)),
      mae = mean(abs_error),
      mape = mean(pct_error),
      .groups = "drop"
    ) %>%
    arrange(target_month_num)
  
  cat("\n\nAccuracy by Target Month:\n")
  cat("(Which Q4 month is hardest to forecast?)\n\n")
  target_summary
  
  # Visualize: MAPE by forecast in
  p9 <- ggplot(in_summary, aes(x = in_month_num, y = mape)) +
    geom_line(size = 1, color = "steelblue") +
    geom_point(size = 3, color = "steelblue") +
    scale_x_continuous(breaks = 5:9, labels = month.abb[5:9]) +
    labs(
      title = "Q4 Forecast Accuracy by Forecast in",
      subtitle = "Does forecast accuracy improve as we approach Q4?",
      x = "Forecast Made In",
      y = "MAPE (%)",
      caption = "Lower is better"
    ) +
    theme_minimal() +
    theme(text = element_text(size = 12))
  p9
  
  # Heatmap: MAPE by in and target month
  if (nrow(q4_eval_df) > 0) {
    heatmap_data <- q4_eval_df %>%
      mutate(
        in_label = month.abb[month(in_month)],
        target_label = month.abb[month(target_month)]
      ) %>%
      group_by(in_label, target_label) %>%
      summarise(mape = mean(pct_error), .groups = "drop")
    
    p10 <- ggplot(heatmap_data, aes(x = target_label, y = in_label, fill = mape)) +
      geom_tile(color = "white") +
      geom_text(aes(label = sprintf("%.1f%%", mape)), color = "white", size = 4) +
      scale_fill_gradient(low = "darkgreen", high = "darkred", name = "MAPE") +
      labs(
        title = "Q4 Forecast Accuracy Heatmap",
        subtitle = "MAPE by forecast in (rows) and target month (columns)",
        x = "Target Month (What we're forecasting)",
        y = "Forecast in (When we make the forecast)"
      ) +
      theme_minimal() +
      theme(text = element_text(size = 12))
    p10
  }
  
  # Key insights
  improvement <- in_summary$mape[nrow(in_summary)] - in_summary$mape[1]
  if (improvement < 0) {
    cat(sprintf("✓ Forecast accuracy IMPROVES from May to September (MAPE decreases by %.1f%%)\n", 
                abs(improvement)))
    cat("  → Knowing more recent data helps predict Q4\n")
  } else {
    cat(sprintf("⚠ Forecast accuracy does NOT improve significantly from May to September\n"))
    cat("  → Model performance is stable across forecast horizons\n")
  }
  
  hardest_month <- target_summary$target_label[which.max(target_summary$mape)]
  cat(sprintf("\n✓ Hardest Q4 month to forecast: %s (MAPE: %.1f%%)\n", 
              hardest_month, max(target_summary$mape)))
  
  easiest_month <- target_summary$target_label[which.min(target_summary$mape)]
}

