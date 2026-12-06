# Inputs: k = num of responses, p = lag order (1, 3), rho = target spectral radius
#         bands = num of superdiagonals, gamma = magnitude of cross-var effect 
# Output: List of p kxk matrices
# FUNCTION for constructing the true endogenous 
# coefficient matrix (upper triangular) at each lag
make_Phi <- function(k, p, rho, bands, gamma) {
  
  # Own-variable effects on the main diagonal (temporal dependence)
  base <- diag(k)
  
  # Cross-variable effects on superdiagonals (cross-variable dependence)
  for (b in seq_len(bands)) {
    rows <- seq_len(k - b)
    cols <- rows + b
    base[cbind(rows, cols)] <- gamma / rho # Controllable eigenvalue structure
  }
  
  # Assigning the relative strength of each lag
  # VAR(1): All endo effects occur at lag 1
  # VAR(3): Endo effects distributed across lags 1, 2, and 3 
  w <- if (p == 1) 1 else c(.6, .3, .1) # relative weights of .6, .3, .1
  stopifnot(length(w) == p)
  
  # Scaling constant so companion matrix has target spectral radius
  # VAR(1): base matrix multiplied by rho
  # VAR(3): stability depends on the eigenvalues of the companion matrix,
  #         let scale * w_l be the own-variable coeff at lag l
  #         1 = sum((scale * w_l) / rho^l)
  #         scale = 1 / sum(w_l / rho^l)
  scale <- 1 / sum(w / rho ^ seq_len(p))
  
  # Calculating own-variable coefficient for each lag
  lag_coefficients <- scale * w
  
  # Multiplying base matrix by each lag-specific coeff to get the true coefficient matrices
  Phi <- lapply(
    lag_coefficients,
    function(a) a * base
  )
  
  # Naming coeff matrices
  names(Phi) <- paste0("Phi", seq_len(p))
  
  return(Phi)
}