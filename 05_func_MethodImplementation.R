# Inputs: sim = simulated dataset, p = endo lag order
#         s = exo lag order
# Output: Predictor matrix X, response matrix Y, and target times
# FUNCTION for creating lagged predictor and response matrices
create_lagged_regression_data <- function(sim, p, s) {
  
  # Identifying time obs with all required lags available
  tt <- seq.int(max(p, s) + 1L, nrow(sim$y))
  
  # Extract current endo responses
  Y <- sim$y[tt, , drop = FALSE]
  
  # Initialize empty predictor matrix
  X <- matrix(numeric(0), nrow = length(tt), ncol = 0)
  
  # Add lagged endo observations to predictor matrix
  for (ell in seq_len(p)) {
    X <- cbind(X, sim$y[tt - ell, , drop = FALSE])
  }
  
  # Add lagged exo observations to predictor matrix
  for (j in seq_len(s)) {
    X <- cbind(X, sim$x[tt - j, , drop = FALSE])
  }
  
  return(list(X = X, Y = Y, time = tt))
}

# Inputs: res = BigVAR model results
#         nm = name of requested result slot
# Output: Mean of requested numeric values (scalar) or NA

# FUNCTION for extracting numeric results from BigVAR
#          (BigVAR uses S4 objects, not S3, so we gotta use slots)
get_slot <- function(res, nm) {
  
  # Return NA if requested slot does not exist
  if (!nm %in% methods::slotNames(res)) return(NA_real_)
  
  # Extract requested values and convert to numeric
  v <- as.numeric(methods::slot(res, nm))
  
  # Return NA if values are empty, missing, or infinite
  if (!length(v) || any(!is.finite(v))) return(NA_real_)
  
  # Return mean of extracted values
  return(mean(v))
}




# Inputs: sim = simulated dataset, a = simulation condition
#         method = estimation method (OLS or Basic)
#         include_x = whether to include exo effects (TRUE/FALSE)
#         Uses k and grid from simulation setup
# Output: Model status, forecasts, actual observations,
#         estimated coeffs, test times, lambda, and MSFEs
# FUNCTION for fitting a VAR or VARX model to one simulated dataset
fit_model <- function(sim, a, method, include_x) {
  
  #### Preparing data for model fitting
  # Endo and exo lag orders (s = 0 for VAR)
  p <- a$p
  s <- if (include_x) a$s else 0L
  
  # Boundaries for initialization, validation, and test sets
  T1 <- floor(a$T / 3)
  T2 <- floor(2 * a$T / 3)
  
  # Identify test times and extract actual test observations
  # Same test observations for VAR and VARX
  tt <- seq.int(T2 + 1L, a$T)
  actual <- sim$y[tt, , drop = FALSE]
  
  # Create lagged predictor and response matrices
  d <- create_lagged_regression_data(sim, p, s)
  
  #### Fitting unregularized VAR/VARX using OLS
  if (method == "OLS") {
    # Add intercept column to predictor matrix
    X <- cbind(1, d$X)
    # Initialize matrix for storing test forecasts
    pred <- matrix(NA_real_, length(tt), k)
    
    # Generate forecasts using expanding training windows
    for (i in seq_along(tt)) {
      # Select training observations before forecast time
      idx <- which(d$time < tt[i])
      # Identify row corresponding to forecast time
      target <- match(tt[i], d$time)
      # QR decomposition of training predictor matrix
      q <- qr(X[idx, , drop = FALSE])
      # Checking full column rank before estimating OLS coeffs
      if (q$rank < ncol(X)) 
        return(list(status = "Rank deficient OLS test design"))
      # Estimate OLS coeffs
      b <- qr.coef(q, d$Y[idx, , drop = FALSE])
      # Generate one-step-ahead forecast
      pred[i, ] <- X[target, , drop = FALSE] %*% b
    }
    
    # Refit OLS using all observations to obtain final coeffs
    q <- qr(X)
    
    # Check full column rank
    if (q$rank < ncol(X)) 
      return(list(status = "Rank deficient OLS final design"))
    
    b <- qr.coef(q, d$Y)
    
    # Return OLS results (exclude intercept from coeffs)
    # Lambda and BigVAR-specific results are not applicable
    return(list(
      status = "OK",
      pred = pred,
      actual = actual,
      coef = b[-1, , drop = FALSE],
      time = tt,
      lambda = NA_real_,
      package_loss = NA_real_,
      mean_bench = NA_real_,
      rw_bench = NA_real_
    ))
  }
  
  
  #### Fitting regularized VAR/VARX using Basic LASSO
  
  # Specify Basic LASSO penalty
  struct <- "Basic"
  
  # Combine endo and exo observations for VARX
  # BigVAR requires exo variables in the final columns
  dat <- if (include_x) cbind(sim$y, sim$x) else sim$y
  
  # Specify VARX settings (lagged exo effects only)
  varx <- if (include_x) 
    list(k = k, s = s, contemp = FALSE) else list()
  
  
  #### Constructing BigVAR model (rolling cross-var)
  # Initialization: observations 1 to T1
  # Validation: T1+1 to T2 (to select optimal lambda)
  # Testing: T2+1 to T (to evaluate forecasts)
  # Lambda remains fixed during testing
  
  mod <- BigVAR::constructModel(dat,
                                p = p,
                                struct = struct,
                                gran = grid,
                                h = 1,
                                cv = "Rolling",
                                verbose = FALSE,
                                IC = FALSE,
                                VARX = varx,
                                T1 = T1,
                                T2 = T2,
                                window.size = 0,
                                rolling_oos = FALSE)
  
  #### Fitting model and extracting results
  
  # Fit model, select optimal lambda, and generate test forecasts
  res <- BigVAR::cv.BigVAR(mod)
  
  # Extract test forecasts and final estimated coeffs
  pred <- as.matrix(res@preds)
  est <- as.matrix(res@betaPred)
  
  # Check dimensions and finite values of forecasts and coeffs
  stopifnot(
    identical(dim(pred), dim(actual)),
    all(is.finite(pred)),
    nrow(est) == k,
    ncol(est) == 1 + k * p + s,
    all(is.finite(est)))
  
  #### Verifying test MSFE
  
  # Extract test MSFE calculated by BigVAR
  package_loss <- get_slot(res, "OOSMSFE")
  # Manually calculate test MSFE
  # Sum squared errors across responses, average across time
  loss_sum <- mean(rowSums((actual - pred)^2))
  
  # Check that manual and BigVAR MSFEs agree
  if (!is.finite(package_loss) || 
      !isTRUE(all.equal(package_loss, loss_sum, tolerance = 1e-5)))
    stop(sprintf(
      "BigVAR forecast alignment/loss check failed: slot=%g, recomputed=%g",
      package_loss, loss_sum
    ))
  
  
  #### Returning model results
  # NOTE, excluding intercept and transpose estimated coeff matrix
  # so coeff dimensions are consistent with OLS results
  return(list(
    status = "OK",
    pred = pred,
    actual = actual,
    coef = t(est[, -1, drop = FALSE]),
    time = tt,
    lambda = get_slot(res, "OptimalLambda"),
    package_loss = package_loss,
    mean_bench = get_slot(res, "MeanMSFE"),
    rw_bench = get_slot(res, "RWMSFE")
  ))
}