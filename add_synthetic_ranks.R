# ============================================================================
# ADD PREMIUM RANK DATA TO EXISTING SYNTHETIC DATA
# ============================================================================
# This assumes you already have insurance_data generated

library(tidyverse)

# Function to add premium rank data
add_premium_rank <- function(insurance_data) {
  
  # Simulate market with ~10 competitors
  n_competitors <- 20
  
  insurance_with_rank <- insurance_data %>%
    mutate(
      year_val = year(month),
      month_val = month(month)
    ) %>%
    rowwise() %>%
    mutate(
      # For each row, simulate competitor premiums
      # Competitors cluster around market_premium_change with some variation
      competitors = list({
        if (month_val >= 10) {
          # Q4: actual premium competition
          # Generate competitor premiums centered on market average
          base_premium <- 100  # Base premium level
          competitor_increases <- rnorm(n_competitors - 1, 
                                        mean = market_premium_change, 
                                        sd = 1.5)
          competitor_premiums <- base_premium * (1 + competitor_increases/100)
          your_premium <- base_premium * (1 + own_premium_change/100)
          
          # Calculate rank (1 = cheapest)
          all_premiums <- c(your_premium, competitor_premiums)
          rank <- sum(all_premiums < your_premium) + 1
          
          list(
            your_premium_level = your_premium,
            market_avg_premium = mean(competitor_premiums),
            rank = rank,
            n_cheaper = rank - 1,
            n_more_expensive = n_competitors - rank
          )
        } else {
          # Non-Q4: no active premium competition
          list(
            your_premium_level = NA_real_,
            market_avg_premium = NA_real_,
            rank = NA_real_,
            n_cheaper = NA_real_,
            n_more_expensive = NA_real_
          )
        }
      })
    ) %>%
    ungroup() %>%
    # Unpack the list column
    mutate(
      your_premium_level = sapply(competitors, function(x) x$your_premium_level),
      market_avg_premium = sapply(competitors, function(x) x$market_avg_premium),
      rank = sapply(competitors, function(x) x$rank),
      n_cheaper = sapply(competitors, function(x) x$n_cheaper),
      n_more_expensive = sapply(competitors, function(x) x$n_more_expensive)
    ) %>%
    select(-competitors, -year_val, -month_val) %>%
    mutate(
      # Create rank categories
      rank_category = case_when(
        is.na(rank) ~ NA_character_,
        rank <= 3 ~ "Top3",
        rank <= 6 ~ "Middle",
        TRUE ~ "Bottom"
      ),
      
      # Lagged rank (what was our rank last year same month?)
      rank_lag12 = lag(rank, 12)
    )
  
  return(insurance_with_rank)
}

# Apply to your existing data
insurance_data_with_rank <- add_premium_rank(insurance_data)

# Summary of ranks
cat("=== PREMIUM RANK SUMMARY ===\n\n")

rank_summary <- insurance_data_with_rank %>%
  filter(!is.na(rank)) %>%
  group_by(year(month)) %>%
  summarise(
    q4_months = n(),
    avg_rank = mean(rank),
    min_rank = min(rank),
    max_rank = max(rank),
    times_top3 = sum(rank <= 3),
    .groups = "drop"
  )

print(rank_summary)

# Visualize rank over time
cat("\n")
p_rank <- insurance_data_with_rank %>%
  filter(!is.na(rank)) %>%
  ggplot(aes(x = month, y = rank)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(aes(color = rank_category), size = 3) +
  geom_hline(yintercept = 3.5, linetype = "dashed", color = "darkred", alpha = 0.5) +
  scale_color_manual(
    values = c("Top3" = "darkgreen", "Middle" = "orange", "Bottom" = "darkred"),
    name = "Rank Category"
  ) +
  scale_y_reverse(breaks = 1:10) +
  labs(
    title = "Your Premium Rank Over Time (Q4 months only)",
    subtitle = "1 = Cheapest, 10 = Most Expensive",
    x = "Date",
    y = "Rank"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(p_rank)

# Show relationship between rank and entries
p_rank_entries <- insurance_data_with_rank %>%
  filter(!is.na(rank), month(month) == 12) %>%  # December only
  ggplot(aes(x = rank, y = entries)) +
  geom_point(aes(color = rank_category), size = 4, alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "steelblue") +
  scale_color_manual(
    values = c("Top3" = "darkgreen", "Middle" = "orange", "Bottom" = "darkred")
  ) +
  scale_x_continuous(breaks = 1:10) +
  labs(
    title = "Rank vs December Entries",
    subtitle = "Better rank (lower number) → More entries",
    x = "Premium Rank (1=Cheapest)",
    y = "December Entries",
    color = "Category"
  ) +
  theme_minimal()

print(p_rank_entries)

# Correlation
cat("\n=== RANK vs ENTRIES CORRELATION ===\n")
rank_cor <- insurance_data_with_rank %>%
  filter(!is.na(rank)) %>%
  summarise(
    correlation = cor(rank, entries),
    p_value = cor.test(rank, entries)$p.value
  )

cat(sprintf("Correlation: %.3f (p-value: %.4f)\n", rank_cor$correlation, rank_cor$p_value))

if (rank_cor$correlation < -0.3) {
  cat("✓ Strong negative correlation - better rank predicts more entries!\n")
} else {
  cat("~ Weak correlation - rank might not be a strong predictor\n")
}

# Save for use in modeling
cat("\n\nUpdated data with rank saved to: insurance_data_with_rank\n")
cat("New columns added:\n")
cat("- rank: Your rank (1-10, lower is better)\n")
cat("- rank_category: Top3, Middle, Bottom\n")
cat("- n_cheaper: How many competitors are cheaper\n")
cat("- n_more_expensive: How many competitors are more expensive\n")
cat("- your_premium_level: Absolute premium level\n")
cat("- market_avg_premium: Average competitor premium\n")
cat("- rank_lag12: Your rank same month last year\n")
