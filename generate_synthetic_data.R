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
insurance_data <- generate_insurance_data(2016, 2025)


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

print(p2)

# ============================================================================
# 2. FEATURE ENGINEERING
# ============================================================================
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

# STL Decomposition
cat("STL Decomposition...\n")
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

