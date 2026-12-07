source("00_Requirements.R")
source("08_data_loading.R")
source("09_data_preprocessing.R")

############ Model settings #################

T <- nrow(Y)

# Lag order
p_lag <- 1
s_lag <- 1

# Forecast horizon
h <- 1

# Rolling cross-validation settings
T1 <- floor(T / 3)
T2 <- floor(2 * T / 3)

# VARX specification:
# First 4 columns are endogenous variables
# Exogenous variables enter with 1 lag
VARX_spec <- list(
  k = ncol(Y),
  s = s_lag
)

cat("Observations:", T, "\n")
cat("T1:", T1, "\n")
cat("T2:", T2, "\n")


# fit_horizons.R
# Fits VAR-L and VARX-L (Basic, OwnOther) for several forecast horizons and lags.
# Needs these objects from the Rmd: Y, YZ, T1, T2
#   Y  = endogenous series (unemployment rates), YZ = cbind(Y, X) with X the exogenous series
# p = lags of the endogenous series, s = lags of the exogenous series, h = forecast horizon

stopifnot(exists("Y"), exists("YZ"), exists("T1"), exists("T2"))
library(BigVAR)

fit_horizon <- function(h, p = 1, s = 1, gran = c(25, 10)) {
  k <- ncol(Y)            # number of endogenous series
  m <- ncol(YZ) - k       # number of exogenous series
  
  fit <- function(data, struct, varx = NULL) {
    args <- list(Y = data, p = p, struct = struct, gran = gran,
                 h = h, cv = "Rolling", T1 = T1, T2 = T2, verbose = FALSE)
    if (!is.null(varx)) args$VARX <- varx          # VARX-L only
    cv.BigVAR(do.call(constructModel, args))
  }
  
  fits <- list(
    "VAR-L Basic"     = fit(Y,  "Basic"),
    "VAR-L OwnOther"  = fit(Y,  "OwnOther"),
    "VARX-L Basic"    = fit(YZ, "Basic",    list(k = k, s = s)),
    "VARX-L OwnOther" = fit(YZ, "OwnOther", list(k = k, s = s))
  )
  
  # Sanity check: coefficient counts must match the intended model
  stopifnot(
    ncol(fits[["VAR-L Basic"]]@betaPred)  - 1 == k * p,           # VAR-L: k*p columns
    ncol(fits[["VARX-L Basic"]]@betaPred) - 1 == k * p + m * s    # VARX-L: k*p + m*s columns
  )
  
  table <- do.call(rbind, lapply(names(fits), function(nm) {
    r <- fits[[nm]]
    data.frame(Lags_Y = p, Lags_X = s, Horizon = h, Model = nm,
               Lambda        = r@OptimalLambda,
               OOS_MSFE      = mean(r@OOSMSFE),
               Rel_to_Mean   = mean(r@OOSMSFE) / mean(r@MeanMSFE),
               Rel_to_RW     = mean(r@OOSMSFE) / mean(r@RWMSFE),
               Sparsity      = mean(r@betaPred[, -1] == 0),
               At_Lower_Edge = r@OptimalLambda <= min(r@LambdaGrid) * 1.001,
               At_Upper_Edge = r@OptimalLambda >= max(r@LambdaGrid) / 1.001)
  }))
  
  # Paired gap (Basic): positive = VARX-L had the smaller loss
  d <- fits[["VAR-L Basic"]]@OOSMSFE - fits[["VARX-L Basic"]]@OOSMSFE
  gap <- data.frame(Lags_Y = p, Lags_X = s, Horizon = h,
                    Gap = mean(d), SE = sd(d) / sqrt(length(d)))
  
  list(table = table, gap = gap, fits = fits)
}



