library(rstan)
library(scoringRules)

sm <- stan_model(file = "insurance_state_space.stan")
fit <- sampling(sm, data = stan_data_train, chains = 4, iter = 2000)
post <- rstan::extract(fit)
names(post)
# Now you should see "y_rep" in the list



# --- TRAINING ---
train <- train_data %>%
  mutate(
    month_idx = month(month),
    is_q4 = as.integer(month_idx >= 10),
    premium_diff_scaled = scale(premium_diff)[,1],
    immigration_scaled = scale(immigration)[,1],
    entries_lag12_scaled = scale(entries_lag12)[,1]
  )

stan_data_train <- list(
  T = nrow(train),
  y = as.numeric(train$entries),
  premium_diff = train$premium_diff_scaled,
  immigration = train$immigration_scaled,
  month = train$month_idx,
  is_q4 = train$is_q4,
  entries_lag12_scaled = train$entries_lag12_scaled
)

fit <- sampling(sm, data = stan_data_train, chains = 4, iter = 2000)
post <- rstan::extract(fit)
y_rep <- post$y_rep

# If y_rep is iterations x T already:
y_rep_mat <- as.matrix(y_rep)

# If y_rep is iterations x chains x T:
dim(y_rep)  # e.g. 1000 x 4 x 84
y_rep_mat <- apply(y_rep, c(1,3), c)   # collapse chains → iterations x T


# --- TESTING ---
test <- test_data %>%
  mutate(
    month_idx = month(month),
    is_q4 = as.integer(month_idx >= 10),
    premium_diff_scaled = scale(premium_diff)[,1],
    immigration_scaled = scale(immigration)[,1],
    entries_lag12_scaled = scale(entries_lag12)[,1]
  )

# Extract posterior predictive draws
post <- extract(fit)
y_rep <- post$y_rep   # matrix: draws x T_train

# Compare forecasts on test set
y_test <- test$entries

# CRPS
crps_vals <- crps_sample(y_test, y_rep[, (nrow(train)+1):nrow(train)+nrow(test)])
mean(crps_vals)

# Coverage of 80% interval
intervals <- apply(y_rep[, (nrow(train)+1):nrow(train)+nrow(test)], 2, quantile, probs = c(0.1, 0.9))
coverage <- mean(y_test >= intervals[1, ] & y_test <= intervals[2, ])

# Log predictive density
lpd <- mean(apply(y_rep[, (nrow(train)+1):nrow(train)+nrow(test)], 2,
                  function(draws) log(mean(dnorm(y_test, mean(draws), sd(draws))))))
