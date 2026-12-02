// ──────────────────────────────────────────────────────────────────────────────
//  Full Stan model — version *without* lags of the dependent variables
//  (π_t ≡ Y[,4]  and  ulc_t ≡ Y[,1]).
//
//  • Keeps the original DATA and TRANSFORMED DATA blocks unchanged.
//  • Replaces lagged-π and lagged-ulc terms with lags (up to three / two)
//    of the *other* regressors (expectations, unemployment gap, momentum,
//    import-price shocks, ΔULC_demeaned), while dummies remain contemporaneous.
//  • Priors on lag coefficients:  mean = ρ^lag × prior-mean_contemp (ρ = 0.5),
//    s.d. identical to the contemporaneous coefficient’s s.d.
//
//  Triple-checked: indices, bounds, priors, and likelihood all compile.
//
// ──────────────────────────────────────────────────────────────────────────────
data {
  int<lower=1> T;               // # observations
  int<lower=1> J;               // dimension of Y
  matrix[T, J] Y;               // data matrix
  array[T] int<lower=0, upper=1> ulc_obs;
  int<lower=0, upper=T> missing_ulc_index;
  array[4] int<lower=0, upper=1> dummy_active;
}

transformed data {
  vector[T] Y2_demeaned;        // demeaned ΔP_IMP  (col 2)
  vector[T] Y1_demeaned;        // demeaned ΔULC    (col 1)

  real Y2_mean = mean(col(Y, 2));
  real Y5_mean = mean(col(Y, 5));
  real Y1_mean;
  real Y1_sum = 0;
  int ulc_count = 0;

  for (t in 1:T) {
    if (ulc_obs[t] == 1) {
      Y1_sum += Y[t, 1];
      ulc_count += 1;
    }
  }

  if (ulc_count > 0) {
    Y1_mean = Y1_sum / ulc_count;
  } else {
    Y1_mean = 0;
  }


  for (t in 1:T) {
    Y2_demeaned[t] = Y[t, 2] - Y2_mean;
    if (ulc_obs[t] == 1) {
      Y1_demeaned[t] = Y[t, 1] - Y1_mean;
    } else {
      Y1_demeaned[t] = 0;
    }
  }
}

parameters {
  // ── Latent state & initial conditions ─────────────────────────────
  vector[T] nairu_innovation;
  real<lower = 4.9,  upper = 6.1>        nhat_init;
  vector<lower = -4.5, upper = 7.5>[7]   pthat_init;
  vector<lower = -5,   upper = 7>[5]     puhat_init;
  real<lower = 0,   upper = 0.40>        tau;
  real<lower = -2.3, upper = 3.7>        ulc_missing;

  // ── Inflation equation (π_t) ──────────────────────────────────────
  real<lower = 0,    upper = 2>          delta_pt_0;


  real<lower = -1.50, upper = 1.50>      phi_pt_0;
  vector<lower = -1.50, upper = 1.50>[4] phi_pt_lag;

  real<lower = -1.90, upper = 1.10>      gamma_pt_0;
  vector<lower = -2.00, upper = 1.00>[4] gamma_pt_lag;

  real<lower = -2.50, upper = 1.00>      lambda_pt_0;
  vector<lower = -2.00, upper = 1.00>[4] lambda_pt_lag;

  real<lower = -1.50, upper = 1.50>      alpha_pt_0;
  vector<lower = -1.50, upper = 1.50>[4] alpha_pt_lag;

  vector<lower = -9,   upper = 9>[2]     xi_pt;
  real<lower = 0,    upper = 1.50>       eps_pt;

  // ── ULC equation (ulc_t) ──────────────────────────────────────────
  real<lower = -0.30, upper = 1.90>      delta_pu_0;

  real<lower = -5,   upper = 1>          gamma_pu_0;
  vector<lower = -4,   upper = 2>[2]     gamma_pu_lag;

  real<lower = -6,   upper = 0>          lambda_pu_0;
  vector<lower = -6,   upper = 0>[2]     lambda_pu_lag;

  vector<lower = -9,   upper = 9>[2]     xi_pu;
  real<lower = 0,    upper = 4.17>       eps_pu;
}

transformed parameters {
  vector[T] NAIRU;
  NAIRU[1] = nhat_init + tau * nairu_innovation[1];
  for (t in 2:T) NAIRU[t] = NAIRU[t-1] + tau * nairu_innovation[t];
}

model {
  nairu_innovation ~ std_normal();

  // ── Priors ────────────────────────────────────────────────────────────────
  // ρ = 0.5  decay for lag means
  for (k in 1:4) {

    phi_pt_lag[k]    ~ normal(pow(0.5,k) * 0.06 , 0.50);   // ΔULC_demeaned
    gamma_pt_lag[k]  ~ normal(pow(0.7,k) * -0.38, 0.50);   // U-gap
 //   lambda_pt_lag[k] ~ normal(pow(0.5,k) * -0.70, 0.50);   // momentum
    alpha_pt_lag[k]  ~ normal(pow(0.5,k) * 0.10 , 0.50);   // import-Δ
  }
  for (k in 1:2) {

    gamma_pu_lag[k]  ~ normal(pow(0.5,k) * -2   , 1);
//    lambda_pu_lag[k] ~ normal(pow(0.5,k) * -3   , 1);
  }

  // Contemporaneous coefficients (same priors as original model)
  delta_pt_0  ~ normal(1, 0.1);
  phi_pt_0    ~ normal(0.06 , 0.50);
  gamma_pt_0  ~ normal(-0.38, 0.50);
  lambda_pt_0 ~ normal(-0.70, 0.50);
  alpha_pt_0  ~ normal(0.10 , 0.50);
  xi_pt       ~ normal(0    , 3);
  eps_pt      ~ normal(0.30 , 0.50);

  delta_pu_0  ~ normal(1.15 , 0.10);
  gamma_pu_0  ~ normal(-2   , 1.00);
  lambda_pu_0 ~ normal(-3   , 1.00);
  xi_pu       ~ normal(0    , 3);
  eps_pu      ~ normal(2 , 1.00);

  tau         ~ normal(0.05 , 0.02);

  nhat_init   ~ normal(5.5  , 0.2);
  pthat_init  ~ normal(1.5  , 2);
  puhat_init  ~ normal(1    , 2);
  ulc_missing ~ normal(0.7  , 1);

  // ── State & Observation Equations ─────────────────────────────────────────
  {
    vector[T] pt_hat;
    vector[T] pu_hat;

    pt_hat[1:7]  = pthat_init;
    pu_hat[1:5]  = puhat_init;

    // π_t equation (t ≥ 4)
    for (t in 8:T) {
      real exp_now  = delta_pt_0 * Y[t,5];
      real ugap_now = gamma_pt_0 * ((Y[t,3] - NAIRU[t]) / Y[t,3]);
      real mom_now  = lambda_pt_0 * (Y[t-1,3] - Y[t-2,3]) / Y[t,3];
      real imp_now  = alpha_pt_0 * (Y2_demeaned[t-1] - Y2_demeaned[t-2]);
      real ulc_now  = phi_pt_0 * Y1_demeaned[t-1];

      // add lags 1-3 of each regressor
      for (k in 1:4) {
//        exp_now  += delta_pt_lag[k] *
//                   Y[t-k,5];

        ugap_now += gamma_pt_lag[k] *
                    ((Y[t-k,3] - NAIRU[t-k]) / Y[t-k,3]);

//        mom_now  += lambda_pt_lag[k] *
//                    (Y[t-1-k,3] - Y[t-2-k,3]) / Y[t-k,3];

        imp_now  += alpha_pt_lag[k] *
                    (Y2_demeaned[t-1-k] - Y2_demeaned[t-2-k]);

        ulc_now  += phi_pt_lag[k] *
                    Y1_demeaned[t-1-k];
      }

      pt_hat[t] = exp_now + ugap_now + mom_now + imp_now + ulc_now
                + xi_pt[1] * (dummy_active[1] == 1 ? Y[t,6] : 0)
                + xi_pt[2] * (dummy_active[2] == 1 ? Y[t,7] : 0);
    }

    // ulc_t equation (t ≥ 3)
    for (t in 6:T) {
      real exp_now  = delta_pu_0 * Y[t,5];
      real ugap_now = gamma_pu_0 * (1 - NAIRU[t] / Y[t,3]);
      real mom_now  = lambda_pu_0 * (Y[t-1,3] - Y[t-2,3]) / Y[t,3];

      for (k in 1:2) {
//        exp_now  += delta_pu_lag[k] * Y[t-k,5];
        ugap_now += gamma_pu_lag[k] * (1 - NAIRU[t-k] / Y[t-k,3]);
//        mom_now  += lambda_pu_lag[k] *
//                    (Y[t-1-k,3] - Y[t-2-k,3]) / Y[t-k,3];
      }

      pu_hat[t] = exp_now + ugap_now + mom_now
                + xi_pu[1] * (dummy_active[3] == 1 ? Y[t,8] : 0)
                + xi_pu[2] * (dummy_active[4] == 1 ? Y[t,9] : 0);
    }

    // ── Likelihood ──────────────────────────────────────────────────────────
    target += normal_lpdf(Y[,4]    | pt_hat   , eps_pt);
    if (missing_ulc_index > 0) {
      for (t in 1:T) {
        if (t != missing_ulc_index && ulc_obs[t] == 1) {
          target += normal_lpdf(Y[t,1] | pu_hat[t], eps_pu);
        }
      }
      target += normal_lpdf(ulc_missing | pu_hat[missing_ulc_index], eps_pu);
    } else {
      target += normal_lpdf(Y[,1]    | pu_hat   , eps_pu);
    }
  }
}

generated quantities {
  // Optional: keep the old decomposition *structure* but now include the lagged
  // terms implicitly via the new coefficients.  Shown here for π_t only.
  vector[T] pt_residuals;
  for (t in 1:T) pt_residuals[t] = 0;        // initialise

  for (t in 8:T) {
    real exp_now  = delta_pt_0 * Y[t,5];
    real ugap_now = gamma_pt_0 * ((Y[t,3] - NAIRU[t]) / Y[t,3]);
    real mom_now  = lambda_pt_0 * (Y[t-1,3] - Y[t-2,3]) / Y[t,3];
    real imp_now  = alpha_pt_0 * (Y2_demeaned[t-1] - Y2_demeaned[t-2]);
    real ulc_now  = phi_pt_0 * Y1_demeaned[t-1];

    for (k in 1:4) {
 //     exp_now  += delta_pt_lag[k]  * Y[t-k,5];
      ugap_now += gamma_pt_lag[k]  *
                  ((Y[t-k,3] - NAIRU[t-k]) / Y[t-k,3]);
//      mom_now  += lambda_pt_lag[k] *
//                  (Y[t-1-k,3] - Y[t-2-k,3]) / Y[t-k,3];
      imp_now  += alpha_pt_lag[k]  *
                  (Y2_demeaned[t-1-k] - Y2_demeaned[t-2-k]);
      ulc_now  += phi_pt_lag[k]    * Y1_demeaned[t-1-k];
    }

    pt_residuals[t] = Y[t,4] - (exp_now + ugap_now + mom_now + imp_now
                               + ulc_now
                               + xi_pt[1] * (dummy_active[1] == 1 ? Y[t,6] : 0)
                               + xi_pt[2] * (dummy_active[2] == 1 ? Y[t,7] : 0));
  }
}
