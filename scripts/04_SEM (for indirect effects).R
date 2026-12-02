library(lavaan)

# Recode X variables into binary with 0 and 1 as values (for lavaan) ------


# Fit parallel mediation model -----
parallel_cov_model <- '
  # 1. Mediator regressions (a paths + covariates)
  M1 ~ a1_x1*X1 + a1_x2*X2 + C1 + C2 + C3
  M2 ~ a2_x1*X1 + a2_x2*X2 + C1 + C2 + C3

  # 2. Outcome regression (direct c-prime paths + b paths + covariates)
  Y  ~ c_x1*X1 + c_x2*X2 + b1*M1 + b2*M2 + C1 + C2 + C3

  # 3. Residual covariance between parallel mediators
  M1 ~~ M2

  # 4. Defined Parameters: Indirect & Total Effects for X1
  ind_X1_M1  := a1_x1 * b1
  ind_X1_M2  := a2_x1 * b2
  tot_ind_X1 := ind_X1_M1 + ind_X1_M2
  tot_X1     := c_x1 + tot_ind_X1

  # 5. Defined Parameters: Indirect & Total Effects for X2
  ind_X2_M1  := a1_x2 * b1
  ind_X2_M2  := a2_x2 * b2
  tot_ind_X2 := ind_X2_M1 + ind_X2_M2
  tot_X2     := c_x2 + tot_ind_X2

  # Optional: Contrast indirect effects within each predictor
  diff_X1    := ind_X1_M1 - ind_X1_M2
  diff_X2    := ind_X2_M1 - ind_X2_M2
'

# Fit model with bootstrapping (use bootstrap = 5000 for final results)
set.seed(1234)
fit <- sem(parallel_cov_model, data = your_data, se = "bootstrap", bootstrap = 1000)

# Extract results with percentile bootstrap CIs
parameterEstimates(fit, boot.ci.type = "perc", standardized = TRUE)