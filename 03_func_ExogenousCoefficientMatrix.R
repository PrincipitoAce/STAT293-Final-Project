# Inputs: k = responses; s = exogenous lag order; strength = None/Weak/Strong
#         n_effects = count of nonzero coeffs
# Output: list of kx1 matrices
# FUNCTION for constructing the true exogenous coeffs, including zero-effect conditions
#          output is s matrices with k rows and 1 exo var/column
make_beta <- function(k, s, strength, n_effects) {
  
  # Initializing each exo lag matrix as zero vector/matrix (only 1 exo var/col)
  beta <- lapply(seq_len(s), function(j) matrix(0, k, 1))
  names(beta) <- paste0("beta", seq_len(s))
  # If num of nonzero exo effects is 0, then return zero matrix
  if (n_effects == 0) return(beta) 
  
  # Weak and strong coeff magnitudes based on strength (Weak or Strong)
  values <- switch (strength, Weak = c(.2, .15), 
                    Strong = c(.7, .5), 
                    stop("Invalid strength"))
  
  # Determining which 10 endo vars are affected by exo var
  rows <- c(1, 3, 5, 7, 9, 11, 13, 15, 17, 19)[seq_len(n_effects)]
  
  #### Determining which exo lags receive effect
  # If lag = 1, all 10 exo effects are in lag 1
  # Else, lag = 3 so there's 4 effects in lag 1, 
  #                          3 effects in lag 2, 
  #                          3 effects in lag 3
  lags <- if (s == 1) rep(1, n_effects) else c(rep(1, 4), rep(2, 3), rep(3, 3))
  stopifnot(length(lags) == n_effects) # checks all exo coeffs have lag
  
  # Assigning exo coeffs
  for (i in seq_len(n_effects)) {
    lag <- lags[i]
    row <- rows[i]
    
    # Coeff magnitude
    if (i %% 2 == 1) {
      value_index <- 1
    } else {
      value_index <- 2
    }

    # Insert coeff into matrix
    beta[[lag]][row, 1] <- values[value_index]
  }
  return(beta)
}
