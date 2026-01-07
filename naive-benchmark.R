# ============================================================================
# NAIVE BENCHMARK FOR Q4 FORECASTS
# ============================================================================

cat("\n\n=== NAIVE BENCHMARK COMPARISON ===\n\n")
cat("How does our SARIMAX model compare to simple 'same as last year' forecasts?\n\n")

# Create naive forecasts: "Q4 this year = Q4 last year"
naive_eval <- list()

for (test_year in test_years) {
  # Q4 months we want to forecast
  q4_months_current <- yearmonth(paste0(test_year, c("-10", "-11", "-12")))
  q4_months_lastyear <- yearmonth(paste0(test_year - 1, c("-10", "-11", "-12")))
  
  # Get last year's Q4 actuals (these become our "naive forecast")
  naive_forecasts <- insurance_clean %>%
    filter(month %in% q4_months_lastyear) %>%
    select(month, naive_forecast = entries) %>%
    mutate(
      month = month + 12,  # Shift to current year
      year = test_year
    )
  
  # Get current year's Q4 actuals
  current_actuals <- insurance_clean %>%
    filter(month %in% q4_months_current) %>%
    select(month, actual = entries)
  
  # Combine and calculate errors
  if (nrow(naive_forecasts) > 0 && nrow(current_actuals) > 0) {
    comparison <- naive_forecasts %>%
      inner_join(current_actuals, by = "month") %>%
      mutate(
        error = naive_forecast - actual,
        abs_error = abs(error),
        pct_error = abs(error / actual) * 100,
        month_name = month.abb[month(month)]
      )
    
    if (nrow(comparison) > 0) {
      naive_eval[[length(naive_eval) + 1]] <- comparison
    }
  }
}

if (length(naive_eval) > 0) {
  naive_df <- bind_rows(naive_eval)
  
  # Overall naive performance
  naive_overall <- naive_df %>%
    summarise(
      method = "Naive (Last Year)",
      n_forecasts = n(),
      rmse = sqrt(mean(error^2)),
      mae = mean(abs_error),
      mape = mean(pct_error),
      .groups = "drop"
    )
  
  cat("Naive Forecast Performance:\n")
  print(naive_overall)
  
  # By month
  naive_by_month <- naive_df %>%
    group_by(month_name) %>%
    summarise(
      n = n(),
      rmse = sqrt(mean(error^2)),
      mae = mean(abs_error),
      mape = mean(pct_error),
      .groups = "drop"
    )
  
  cat("\n\nNaive Performance by Month:\n")
  print(naive_by_month)
  
  # Compare with SARIMAX results from earlier Q4 analysis
  # Check if we have Q4 evaluation results from the previous section
  if (length(q4_forecast_eval) > 0) {
    cat("\n\n=== MODEL COMPARISON ===\n\n")
    
    # Recreate the evaluation dataframe
    sarimax_eval_df <- bind_rows(q4_forecast_eval)
    
    # Calculate SARIMAX performance by origin month
    # The origin column is called 'in_month'
    sarimax_by_origin <- sarimax_eval_df %>%
      mutate(origin_month_num = month(in_month)) %>%
      group_by(origin_month_num) %>%
      summarise(
        mape = mean(pct_error),
        n = n(),
        .groups = "drop"
      )
    
    cat("SARIMAX Q4 forecast performance by origin month:\n")
    print(sarimax_by_origin)
    cat("\n")
    
    # Get specific values for May and September
    mape_may <- sarimax_by_origin %>% 
      filter(origin_month_num == 5) %>% 
      pull(mape)
    
    mape_sep <- sarimax_by_origin %>% 
      filter(origin_month_num == 9) %>% 
      pull(mape)
    
    # Handle case where we don't have May or Sep forecasts
    if (length(mape_may) == 0) mape_may <- NA_real_
    if (length(mape_sep) == 0) mape_sep <- NA_real_
    
    # Ensure we have scalar values
    if (length(mape_may) > 1) mape_may <- mape_may[1]
    if (length(mape_sep) > 1) mape_sep <- mape_sep[1]
    
    comparison_table <- tibble(
      Method = c("Naive (Last Year)", 
                 "SARIMAX from May", 
                 "SARIMAX from September"),
      MAPE = c(naive_overall$mape[1],
               mape_may,
               mape_sep)
    ) %>%
      mutate(
        Improvement_vs_Naive = (naive_overall$mape[1] - MAPE) / naive_overall$mape[1] * 100
      )
    
    cat("Comparison of forecasting methods:\n")
    comparison_table
    
    # Visual comparison
    cat("\n")
    if (!is.na(mape_may)) {
      improvement <- comparison_table$Improvement_vs_Naive[2]
      if (improvement > 5) {
        cat(sprintf("✓ SARIMAX from May beats naive by %.1f%% - model is adding value!\n", 
                    improvement))
      } else if (improvement > 0) {
        cat(sprintf("~ SARIMAX from May slightly better than naive (%.1f%% improvement)\n",
                    improvement))
      } else {
        cat(sprintf("⚠ SARIMAX from May is WORSE than naive by %.1f%%!\n",
                    abs(improvement)))
        cat("  → Consider using naive forecasts or improving the model\n")
      }
    }
    
    if (!is.na(mape_sep)) {
      improvement <- comparison_table$Improvement_vs_Naive[3]
      if (improvement > 10) {
        cat(sprintf("✓ SARIMAX from September beats naive by %.1f%% - significant improvement!\n",
                    improvement))
      } else if (improvement > 5) {
        cat(sprintf("✓ SARIMAX from September beats naive by %.1f%%\n", improvement))
      }
    }
    
    # Plot comparison
    plot_data <- bind_rows(
      sarimax_by_origin %>% 
        select(origin_month_num, mape) %>%
        mutate(method = "SARIMAX"),
      tibble(
        origin_month_num = 5:9,
        mape = naive_overall$mape[1],
        method = "Naive (Last Year)"
      )
    )
    
    p_comparison <- ggplot(plot_data, aes(x = origin_month_num, y = mape, color = method)) +
      geom_line(size = 1) +
      geom_point(size = 3) +
      scale_x_continuous(breaks = 5:9, labels = month.abb[5:9]) +
      scale_color_manual(values = c("SARIMAX" = "steelblue", "Naive (Last Year)" = "darkred")) +
      labs(
        title = "SARIMAX vs Naive Benchmark",
        subtitle = "Lower is better",
        x = "Forecast Origin Month",
        y = "MAPE (%)",
        color = "Method"
      ) +
      theme_minimal() +
      theme(text = element_text(size = 12), legend.position = "bottom")
    p_comparison
  } else {
    cat("\n\n⚠ No SARIMAX Q4 evaluation results available for comparison\n")
  }
  
} else {
  cat("⚠ Could not calculate naive benchmarks - insufficient historical data\n")
}

cat("\n=== BENCHMARK ANALYSIS COMPLETE ===\n")
