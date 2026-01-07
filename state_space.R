library(tidyverse)
library(lubridate)
library(rstan)

# Assuming you already ran your generate_insurance_data() and feature engineering:
# insurance_enriched, insurance_clean, train_data, test_data exist

# Helper: month index 1..12
month_index <- function(x) as.integer(month(x))

# Scale predictors for stable sampling
scale_vec <- function(v) {
  mu <- mean(v, na.rm = TRUE)
  sdv <- sd(v, na.rm = TRUE)
  if (sdv == 0 || is.na(sdv)) sdv <- 1
  (v - mu) / sdv
}

# Build training matrices
train <- train_data %>%
  mutate(
    month_idx = month_index(month),
    is_q4 = as.integer(month_idx >= 10),
    premium_diff_scaled = scale_vec(premium_diff),
    immigration_scaled = scale_vec(immigration),
    entries_lag12_scaled = scale_vec(entries_lag12)
  )

stan_data <- list(
  T = nrow(train),
  y = as.numeric(train$entries),
  premium_diff = as.numeric(train$premium_diff_scaled),
  immigration = as.numeric(train$immigration_scaled),
  month = as.integer(train$month_idx),
  is_q4 = as.integer(train$is_q4),
  entries_lag12_scaled = as.numeric(train$entries_lag12_scaled)
)

# Compile and sample
options(mc.cores = parallel::detectCores())
rstan_options(auto_write = TRUE)

stan_code <- readChar("insurance_state_space.stan", file.info("insurance_state_space.stan")$size)
sm <- stan_model(model_code = stan_code)

fit <- sampling(
  sm, data = stan_data,
  chains = 4, iter = 2000, warmup = 1000, thin = 1,
  control = list(adapt_delta = 0.9, max_treedepth = 12)
)

print(fit, pars = c("sigma", "sigma_mu", "sigma_p", "beta_q4", "gamma_imm", "delta_p", "phi_depl", "phi_regen"))
# Quick checks
pairs(fit, pars = c("beta_q4", "phi_depl", "phi_regen", "delta_p"))



# posteriors

# Extract posterior means for level, season, pool
S <- length(post$beta_q4)       # number of posterior draws
Tn <- nrow(train)

# Build fitted mean per draw (S x T matrix)
mean_hat_draws <- matrix(NA_real_, nrow = S, ncol = Tn)
s_centered_draws <- post$s_raw - rowMeans(post$s_raw)  # center season per draw

for (s in 1:S) {
  mean_hat_draws[s, ] <-
    post$mu[s, ] +
    s_centered_draws[s, train$month_idx] +
    post$beta_q4[s] * train$is_q4 * train$premium_diff_scaled +
    post$gamma_imm[s] * train$immigration_scaled +
    post$delta_p[s] * post$p[s, ]
}

# Summaries per time point
mean_hat_mean <- apply(mean_hat_draws, 2, mean)
mean_hat_lo <- apply(mean_hat_draws, 2, quantile, probs = 0.1)
mean_hat_hi <- apply(mean_hat_draws, 2, quantile, probs = 0.9)

train_out_ci <- train %>%
  mutate(
    mean_hat = mean_hat_mean,
    lo = mean_hat_lo,
    hi = mean_hat_hi
  )

ggplot(train_out_ci, aes(x = month)) +
  geom_line(aes(y = entries), color = "black") +
  geom_line(aes(y = mean_hat), color = "steelblue") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "steelblue", alpha = 0.2) +
  labs(title = "Fitted mean with 80% credible interval (training)",
       y = "Entries", x = "Month") +
  theme_minimal()




## forecasting

# Fit on all cleaned data to forecast 2024–2025
all <- insurance_clean %>%
  mutate(
    month_idx = month_index(month),
    is_q4 = as.integer(month_idx >= 10),
    premium_diff_scaled = scale_vec(premium_diff),
    immigration_scaled = scale_vec(immigration),
    entries_lag12_scaled = scale_vec(entries_lag12)
  )

  stan_data_all <- list(
    T = nrow(all),
    y = as.numeric(all$entries),
    premium_diff = as.numeric(all$premium_diff_scaled),
    immigration = as.numeric(all$immigration_scaled),
    month = as.integer(all$month_idx),
    is_q4 = as.integer(all$is_q4),
    entries_lag12_scaled = as.numeric(all$entries_lag12_scaled)
  )
  
  fit_all <- sampling(
    sm, data = stan_data_all,
    chains = 4, iter = 2000, warmup = 1000,
    control = list(adapt_delta = 0.9, max_treedepth = 12)
  )
  
  post_all <- rstan::extract(fit_all)
  mu_all <- apply(post_all$mu, 2, mean)
  s_all <- apply(post_all$s_raw, 2, mean); s_all <- s_all - mean(s_all)
  p_all <- apply(post_all$p, 2, mean)
  beta_q4_hat <- mean(post_all$beta_q4)
  gamma_imm_hat <- mean(post_all$gamma_imm)
  delta_p_hat <- mean(post_all$delta_p)
  
  all_pred_mean <- mu_all + s_all[all$month_idx] +
    beta_q4_hat * all$is_q4 * all$premium_diff_scaled +
    gamma_imm_hat * all$immigration_scaled +
    delta_p_hat * p_all
  
  forecast_df <- all %>%
    mutate(pred_mean = all_pred_mean) %>%
    filter(year(month) >= 2024)
  
  ggplot(forecast_df, aes(x = month)) +
    geom_line(aes(y = entries), color = "black") +
    geom_line(aes(y = pred_mean), color = "tomato") +
    labs(title = "Posterior mean forecast: 2024–2025",
         y = "Entries", x = "Month") +
    theme_minimal()
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  







