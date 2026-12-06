# Inputs: a = numerator, b = denominator
# Output: Ratio (scalar) or NA
# FUNCTION for calculating ratios and avoiding division by zero
ratio <- function(a, b) {
  if (b == 0) {
    return(NA_real_)
  } else {
    return(a / b)
  }
}

# Inputs: est = estimated coeff matrix
#         true = true coeff matrix
#         tol = tolerance for identifying nonzero estimated coeffs
# Output: TPR, FPR, and relative Frobenius error

# FUNCTION for evaluating coeff selection and estimation accuracy
selection <- function(est, true, tol = params$selection_tol) {
  # Truly nonzero coeffs
  active <- abs(true) > 0
  # Estimated nonzero coeffs using tolerance
  selected <- abs(est) > tol
  
  #### Calculating selection accuracy
  num_active <- sum(active) # Num of truly nonzero coeffs
  num_inactive <- sum(!active) # Num of truly zero coeffs
  true_positives <- sum(active & selected) # Num of correctly selected nonzero coeffs
  false_positives <- sum(!active & selected) # Number of incorrectly selected nonzero coeffs
  
  # Calculate true and false positive rates
  TPR <- ratio(true_positives, num_active)
  FPR <- ratio(false_positives, num_inactive)
  
  #### Calculating coeff estimation error
  error_norm <- sqrt(sum((est - true)^2)) # Frobenius norm of estimation error
  true_norm <- sqrt(sum(true^2)) # Frobenius norm of true coeff matrix
  rel_error <- ratio(error_norm, true_norm) # Calculate relative Frobenius error

  return(c(
    TPR = TPR,
    FPR = FPR,
    rel_error = rel_error
  ))
}

# Inputs: sim = simulated dataset, a = simulation condition,
#         time = test observation times
# Output: Oracle MSFE (averaged across responses and time)
# FUNCTION for calculating forecast error using the true coeffs
oracle_loss <- function(sim, a, time) {
  # Lagged predictor and response matrices
  d <- create_lagged_regression_data(sim, a$p, a$s)
  # Identify rows corresponding to test times
  idx <- match(time, d$time)
  
  #### Constructing true coeff matrix
  # Combine true endo and exo coeff matrices
  C <- do.call(cbind, c(sim$Phi, sim$beta))
  # Transpose coeff matrix for regression multiplication
  C <- t(C)
  
  #### Generating oracle forecasts
  # Extract test predictors and actual responses
  X_test <- d$X[idx, , drop = FALSE]
  Y_test <- d$Y[idx, , drop = FALSE]
  # Generate forecasts using true coeffs
  pred <- X_test %*% C
  
  #### Calc oracle forecast error
  # Calc squared forecast errors
  squared_errors <- (Y_test - pred)^2
  # Avg squared errors across responses and time
  oracle_MSFE <- mean(squared_errors)
  
  return(oracle_MSFE)
}

# Inputs: fit = fitted VAR/VARX model results
#         sim = simulated dataset and true parameters
#         a = simulation condition
#         include_x = whether model includes exo predictors
#         Uses k and params$selection_tol from setup
# Output: Forecasting, coeff estimation, and selection metrics

# FUNCTION for evaluating the performance of one fitted model
score <- function(fit, sim, a, include_x) {
  # Initializing metrics to NA in case model fitting failed
  empty <- c(
    MSFE = NA,
    MSFE_direct = NA,
    MSFE_other = NA,
    oracle_MSFE = NA,
    relative_oracle = NA,
    Phi_TPR = NA,
    Phi_FPR = NA,
    Phi_error = NA,
    Phi_absolute = NA,
    beta_TPR = NA,
    beta_FPR = NA,
    beta_error = NA,
    beta_absolute = NA,
    Coef_MSE = NA,
    TPR = NA,
    FPR = NA,
    beta_selected = NA,
    beta_rows_selected = NA,
    lambda = NA,
    package_loss = NA,
    mean_bench = NA,
    rw_bench = NA
  )
  
  # Return NA metrics if model fitting failed
  if (fit$status != "OK") {
    return(empty)
  }
  
  #### Calculating forecast accuracy
  
  # Calc squared forecast errors
  squared_errors <- (fit$actual - fit$pred)^2
  # Calc MSFE for each endo response (average across time)
  loss <- colMeans(squared_errors)
  # Calc overall MSFE (average across responses)
  MSFE <- mean(loss)
  
  
  #### Identifying responses with direct exo effects
  # Combine true exo coeff matrices across all s lags
  beta <- do.call(cbind, sim$beta)
  # Identify endo responses with at least one nonzero exo coeff
  direct <- rowSums(abs(beta)) > 0
  # Calc MSFE for directly affected responses
  MSFE_direct <- if (any(direct)) {
    mean(loss[direct])
  } else {
    NA_real_
  }
  
  # Calc MSFE for responses without direct exo effects
  MSFE_other <- if (any(!direct)) {
    mean(loss[!direct])
  } else {
    NA_real_
  }
  
  #### Calculating oracle forecast accuracy
  # Calculate MSFE using true coeffs
  oracle <- oracle_loss(sim, a, fit$time)
  # Compare fitted model MSFE to oracle MSFE
  relative_oracle <- MSFE / oracle
  
  #### Organizing true and estimated coeff matrices
  # Combine true endo coeff matrices across all p lags
  true_Phi <- do.call(cbind, sim$Phi)
  # Transpose estimated coeff matrix
  # Rows = endo responses, columns = lagged predictors
  est_matrix <- t(fit$coef)
  # Extract estimated endo coeffs
  est_Phi <- est_matrix[, seq_len(k * a$p), drop = FALSE]
  
  #### Evaluating endo coeff recovery
  # Calc TPR, FPR, and relative Frobenius error
  P <- selection(est_Phi, true_Phi)
  # Calc absolute Frobenius error
  Phi_absolute <- sqrt(sum((est_Phi - true_Phi)^2))
  
  #### Evaluating exo coeff recovery
  
  if (include_x) {
    
    # Identify columns corresponding to exo coeffs
    beta_cols <- k * a$p + seq_len(a$s)
    # Extract estimated exo coeff matrix
    est_beta <- est_matrix[, beta_cols, drop = FALSE]
    # Calc TPR, FPR, and relative Frobenius error
    B <- selection(est_beta, beta)
    # Calc absolute Frobenius error
    beta_absolute <- sqrt(sum((est_beta - beta)^2))
    # Identify estimated nonzero exo coeffs using tolerance
    selected_beta <- abs(est_beta) > params$selection_tol
    # Count total number of selected exo coeffs
    beta_selected <- sum(selected_beta)
    # Count endo responses with at least one selected exo coeff
    beta_rows_selected <- sum(rowSums(selected_beta) > 0)
    
  } else {
    
    # Exo coeff recovery metrics do not apply to VAR
    est_beta <- NULL
    B <- rep(NA_real_, 3)
    beta_absolute <- NA_real_
    beta_selected <- NA_real_
    beta_rows_selected <- NA_real_
    
  }
  
  
  #### Evaluating overall coeff recovery
  # Combine true coeffs corresponding to fitted model
  if (include_x) {
    true_matrix <- cbind(true_Phi, beta)
  } else {
    true_matrix <- true_Phi
  }
  
  # Calculate overall selection accuracy
  combined <- selection(est_matrix, true_matrix)
  # Calculate mean squared coeff estimation error
  Coef_MSE <- mean((est_matrix - true_matrix)^2)
  
  #### Returning performance metrics
  return(c(
    # Forecast accuracy
    MSFE = MSFE,
    MSFE_direct = MSFE_direct,
    MSFE_other = MSFE_other,
    
    # Oracle comparison
    oracle_MSFE = oracle,
    relative_oracle = relative_oracle,
    
    # Endo coeff recovery
    Phi_TPR = unname(P[1]),
    Phi_FPR = unname(P[2]),
    Phi_error = unname(P[3]),
    Phi_absolute = Phi_absolute,
    
    # Exo coeff recovery
    beta_TPR = unname(B[1]),
    beta_FPR = unname(B[2]),
    beta_error = unname(B[3]),
    beta_absolute = beta_absolute,
    
    # Overall coeff recovery
    Coef_MSE = Coef_MSE,
    TPR = unname(combined[1]),
    FPR = unname(combined[2]),
    
    # Number of selected exo effects and affected responses
    beta_selected = beta_selected,
    beta_rows_selected = beta_rows_selected,
    
    # Additional model fitting results
    lambda = fit$lambda,
    package_loss = fit$package_loss,
    mean_bench = fit$mean_bench,
    rw_bench = fit$rw_bench))
}