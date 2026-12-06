# Inputs: seed, k = responses, burn_in = initial obs to discard, 
#         phi_x = coeff of the exo AR(1) process
# Output: list of independent Gaussians innovations u 
#         and exo AR(1) series x, shared across conditions

# FUNCTION for generating Gaussian innovations and 
#          an independent AR(1) exogenous series
make_shocks <- function(seed, k, burn_in, phi_x) {
  set.seed(seed)
  # Total observations (including burn-in) for T = 200 and T = 400
  N0 <- burn_in + 200
  Nmax <- burn_in + 400
  
  # Generating independent standard Gaussian draws
  u_draws <- rnorm(N0 * k)
  
  # Organizing draws into N0 rows and k endogenous columns
  u0 <- matrix(u_draws, nrow = N0, ncol = k)
  
  #### Generating the exo AR(1) process
  
  # Initialize vector for storing exo observations
  x <- numeric(Nmax)
  
  # Stationary variance of AR(1): 1 / (1 - phi_x^2)
  # Stationary standard deviation: 1 / sqrt(1 - phi_x^2)
  x_sd <- 1 / sqrt(1 - phi_x^2)
  
  # Generate initial exo observation from stationary distribution
  x[1] <- rnorm(1, mean = 0, sd = x_sd)
  
  # Generate original exo AR(1) series
  # x_t = phi_x * x_(t-1) + eta_t
  # eta_t ~ iid N(0, 1)
  for (t in 2:N0) {
    # Generate exo Gaussian innovation
    eta <- rnorm(1)
    # Generate current exo observation
    x[t] <- phi_x * x[t - 1] + eta
  }
  
  #### Extending random draws for T = 400
  #    (the original random draws for T = 200 are preserved)
  
  # Num of additional observations
  N_add <- Nmax - N0
  
  # Generating additional standard Gaussian innovations
  u_add <- matrix(rnorm(N_add * k),
                  nrow = N_add, ncol = k)
  
  # Append additional innovations to original innovations
  u <- rbind(u0, u_add)
  
  # Extend the existing exo AR(1) process
  for (t in (N0 + 1):Nmax) {
    eta <- rnorm(1)
    x[t] <- phi_x * x[t - 1] + eta
  }
  
  return(list(u = u, x = x))
}

# Inputs: a = condition row, truth = true parameter list, shocks = common draws
# Output: Retained y, x, Phi, beta, radius
# FUNCTION that generates 1 dataset using the specified condition and 
#         common random shocks
simulate_one <- function(a, truth, shocks) {
  #### Initializing observations
  # Total observations including burn-in
  N <- burn_in + a$T
  # Initialize endo observations to zero
  y <- matrix(0, nrow = N, ncol = k)
  # Extracting required exo observations from shared AR(1) series
  x <- shocks$x[seq_len(N)]
  
  #### Constructing endo innovations
  # Cholesky decomposition of true innovation cov matrix
  # R is upper triangular and t(R) %*% R = Sigma_u
  R <- chol(truth$Sigma_u)
  
  # Transforming independent Gaussian draws to have cov Sigma_u
  # u_t ~ iid N_k(0, Sigma_u)
  u <- shocks$u %*% R
  
  #### Generating endo time series according to VARX model
  # y_t = sum_l Phi^(l) y_(t-l) + sum_j beta^(j) x_(t-j) + u_t
  for (t in 2:N) {
    # Starting current endo obs with its innovation
    y_t <- u[t, ]
    #### Adding endogenous lagged effects
    available_p <- min(a$p, t - 1) # Num of available endo lags
    
    for (l in seq_len(available_p)) {
      # Extract lagged endo observation
      lagged_y <- y[t - l, ]
      # Extract true endo coeff matrix at lag l
      Phi_l <- truth$Phi[[l]]
      # Calc contribution of endo lag l
      endo_effect <- as.vector(Phi_l %*% lagged_y)
      # Add endo contribution to current observation
      y_t <- y_t + endo_effect
    }
    
    
    #### Adding exogenous lagged effects
    available_s <- min(a$s, t - 1) # Num of available exo lags
    
    for (j in seq_len(available_s)) {
      # Extracting lagged exo observation (scalar)
      lagged_x <- x[t - j]
      # Extracting true exo coeff matrix at lag j
      beta_j <- truth$beta[[j]]
      # Calc contribution of exo lag j
      exo_effect <- as.vector(beta_j * lagged_x)
      # Add exo contribution to current obs
      y_t <- y_t + exo_effect
    }
    # Store generated endo observation at time t
    y[t, ] <- y_t
  }
  
  #### Discarding burn-in observations
  keep <- (burn_in + 1):N
  # Retain endo observations and name endo variables
  y <- y[keep, , drop = FALSE]
  colnames(y) <- paste0("y", seq_len(k))
  # Retain exo observations
  x <- x[keep]
  # Convert exo observations to T x 1 matrix and name variable
  x <- matrix(x, ncol = 1)
  colnames(x) <- "x1"
  
  #### Validity checks
  stopifnot(
    nrow(y) == a$T,
    ncol(y) == k,
    nrow(x) == a$T,
    all(is.finite(y)),
    all(is.finite(x)))
  
  return(list(
    y = y,
    x = x,
    Phi = truth$Phi,
    beta = truth$beta,
    radius = truth$radius
  ))
}