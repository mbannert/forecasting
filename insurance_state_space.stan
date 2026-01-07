// save as insurance_state_space.stan
data {
  int<lower=1> T;                      // time points
  vector[T] y;                         // entries
  vector[T] premium_diff;              // market - own (scaled)
  vector[T] immigration;               // exogenous (scaled)
  int<lower=1, upper=12> month[T];     // month index (1..12)
  int<lower=0, upper=1> is_q4[T];      // 1 if Oct-Dec, else 0
  vector[T] entries_lag12_scaled;      // lag-12 entries (scaled)
}

parameters {
  // Level (random walk)
  vector[T] mu;
  real<lower=0> sigma_mu;

  // Seasonality: 12 monthly effects with sum-to-zero constraint
  vector[12] s_raw;

  // Pool latent state on logit scale (unconstrained), evolves by custom dynamics
  vector[T] z;                         // z_t, p_t = inv_logit(z_t)
  real<lower=0> sigma_p;              // pool evolution noise
  real<lower=0> phi_depl;             // Q4 depletion sensitivity
  real<lower=0> phi_regen;            // off-season regeneration rate

  // Observation model coefficients
  real beta_q4;                        // Q4 premium differential effect
  real gamma_imm;                      // immigration effect
  real delta_p;                        // pool contribution to entries
  real<lower=0> sigma;                // observation noise
}

transformed parameters {
  // Centered seasonal factors
  vector[12] s;
  s = s_raw - mean(s_raw);

  // Switcher pool in (0, 1) via logistic transform
  vector[T] p;
  for (t in 1:T) {
    p[t] = inv_logit(z[t]);
  }
}

model {
  // Priors (tune if needed)
  sigma ~ normal(0, 10);
  sigma_mu ~ normal(0, 1);
  sigma_p ~ normal(0, 1);

  beta_q4 ~ normal(0, 1);
  gamma_imm ~ normal(0, 1);
  delta_p ~ normal(0, 1);

  phi_depl ~ normal(0, 1);             // depletion sensitivity to lagged entries
  phi_regen ~ normal(0, 1);            // off-season regeneration toward 1

  // Level evolution (random walk)
  mu[1] ~ normal(y[1], 50);            // diffuse initial level
  for (t in 2:T) {
    mu[t] ~ normal(mu[t-1], sigma_mu);
  }

  // Seasonality: weakly informative prior
  s_raw ~ normal(0, 2);

  // Pool dynamics on logit scale
  // Initialize around mid-pool (logit(0.7) ~ 0.847), fairly diffuse
  z[1] ~ normal(0.847, 1);
  for (t in 2:T) {
    // Regen off-season (push p toward 1), depletion in Q4 proportional to lagged entries
    real drift = phi_regen * (1 - p[t-1]) * (1 - is_q4[t])
               - phi_depl  * is_q4[t] * entries_lag12_scaled[t];
    z[t] ~ normal(z[t-1] + drift, sigma_p);
  }

  // Observation equation
  for (t in 1:T) {
    real mean_t = mu[t]
                + s[month[t]]
                + beta_q4 * is_q4[t] * premium_diff[t]
                + gamma_imm * immigration[t]
                + delta_p * p[t];
    y[t] ~ normal(mean_t, sigma);
  }
}

generated quantities {
  vector[T] y_rep;   // posterior predictive draws
  for (t in 1:T) {
    real mean_t = mu[t]
                + s[month[t]]
                + beta_q4 * is_q4[t] * premium_diff[t]
                + gamma_imm * immigration[t]
                + delta_p * p[t];
    y_rep[t] = normal_rng(mean_t, sigma);
  }
}
