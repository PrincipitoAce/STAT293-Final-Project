# Inputs: Phi (list of upper triangular lag matrices)
# Output: Spectral radius / largest absolute val companion eigenvalue
# FUNCTION for calc. the largest companion eigenvalue modulus (scalar) and 
#         checking the stability of the true endogenous process
companion_radius <- function(Phi) {
  k <- nrow(Phi[[1]]) # Num of endo vars
  p <- length(Phi) # Num of endo lags
  
  # Looping through lags
  for (l in seq_len(p)) {
    A <- Phi[[l]]
    # Stops checks: is matrix, kxk dims, finite entries, 
    #               upper triangular status
    stopifnot(is.matrix(A),
              all(dim(A) == c(k, k)),
              all(is.finite(A)),
              all(A[lower.tri(A)] == 0))
  }
  
  # Vector for storing the spectral radius of each diagonal companion block
  radii <- numeric(k)
  
  # Looping over each endo var
  for (i in seq_len(k)) {
    # Extract the own-variable coeffs for var i across all p lags
    coefs <- numeric(p)
    for (l in seq_len(p)) {
      coefs[l] <- Phi[[l]][i, i]
    }
    # Constructing p x p companion block
    C_i <- matrix(0, nrow = p, ncol = p)
    
    # Inserting own-variable coeffs into the first row
    C_i[1, ] <- coefs
    
    # Insert 1's on the first subdiagonal if more than one lag
    if (p > 1) {
      for (j in 2:p) {
        C_i[j, j - 1] <- 1
      }
    }
    # Calc the eigenvalues of C_i
    eigenvalues <- eigen(C_i, only.values = TRUE)$values
    # Calc the absolute values of the eigenvalues
    eigenvalue_moduli <- Mod(eigenvalues)
    # Store the spectral radius for variable i
    radii[i] <- max(eigenvalue_moduli)
  }
  # Calc the spectral radius of the full companion matrix
  spectral_radius <- max(radii)
  return(spectral_radius)
}