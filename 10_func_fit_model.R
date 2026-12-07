source("00_requirements.R")
source("08_data_loading.R")
source("09_data_preprocessing.R")

## Model Settings (repeat from 09, just redefining, to make sure it stays reporducible)

T <- nrow(Y)

## Lag order
p_lag <- 4
s_lag <- 4

## Forecast horizon (default)
h <- 1

## Rolling cross-validation settings
T1 <- floor(T / 3)
T2 <- floor(2 * T / 3)

## First 4 columns are endogenous variables
VARX_spec <- list(
  k = ncol(Y),
  s = s_lag
)

cat("Observations:", T, "\n")
cat("T1:", T1, "\n")
cat("T2:", T2, "\n")



## fits VAR-L and VARX-L and both penalties for several forecast horizons and lags

stopifnot(exists("Y"), exists("YZ"), exists("T1"), exists("T2"))
library(BigVAR)

fit_horizon <- function(h, p = 4, s = 4, gran = c(25, 10)) {
  k <- ncol(Y)            ## number of endogenous series
  m <- ncol(YZ) - k       ## number of exogenous series
  
  ## helper fucntion to fit one model using bigvar
  fit <- function(data, struct, varx = NULL) {
    ## setting model specs and cv settings
    args <- list(Y = data, p = p, struct = struct, gran = gran,
                 h = h, cv = "Rolling", T1 = T1, T2 = T2, verbose = FALSE)
    
    ## add the VARX specification when fitting a model with exogenous variables
    if (!is.null(varx)) args$VARX <- varx    
    ## construct model using rolling cv
    cv.BigVAR(do.call(constructModel, args))
  }
  
  ## all 4 models with penalties
  fits <- list(
    "VAR-L Basic"     = fit(Y,  "Basic"),
    "VAR-L OwnOther"  = fit(Y,  "OwnOther"),
    "VARX-L Basic"    = fit(YZ, "Basic",    list(k = k, s = s)),
    "VARX-L OwnOther" = fit(YZ, "OwnOther", list(k = k, s = s))
  )
  
  ## checking coefficient counts match the model
  stopifnot(
    ncol(fits[["VAR-L Basic"]]@betaPred)  - 1 == k * p,           # VAR-L: k*p columns
    ncol(fits[["VARX-L Basic"]]@betaPred) - 1 == k * p + m * s    # VARX-L: k*p + m*s columns
  )
  
  ## creating table with forecasting results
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
  
  ## Comparing OOS forecast errors 
  d <- fits[["VAR-L Basic"]]@OOSMSFE - fits[["VARX-L Basic"]]@OOSMSFE
  gap <- data.frame(Lags_Y = p, Lags_X = s, Horizon = h,
                    Gap = mean(d), SE = sd(d) / sqrt(length(d)))
  
  ## return results table
  list(table = table, gap = gap, fits = fits)
}



