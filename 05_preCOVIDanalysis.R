


##1. Load requirements and prepare data -----------------------

source("00_Requirements.R")
source("01_data_loading.R")
source("02_data_preprocessing.R")


## 2. Remove COVID and post-COVID observations -----------------

## Retain January 2003 through February 2020

model_data_pre_covid <- model_data %>%
  dplyr::filter(date < as.Date("2020-03-01"))


## Check retained observations

cat("Pre-COVID sample size:", nrow(model_data_pre_covid), "\n")
cat("First observation:", min(model_data_pre_covid$date), "\n")
cat("Last observation:", max(model_data_pre_covid$date), "\n")


## 3. Recreate endogenous and exogenous matrices ---------------

Y <- as.matrix(
  model_data_pre_covid[, c(
    "asian", "black", "hispanic", "white"
  )]
)

X <- as.matrix(
  model_data_pre_covid[, c(
    "epu", "cpi", "fed_funds", "labor_force"
  )]
)

## Standardize variables

Y <- scale(Y)
X <- scale(X)

## Combine endogenous and exogenous variables

YZ <- cbind(Y, X)


## 4. Recalculate rolling cross-validation settings -----------

T <- nrow(Y)

T1 <- floor(T / 3)
T2 <- floor(2 * T / 3)

cat("T:", T, "\n")
cat("T1:", T1, "\n")
cat("T2:", T2, "\n")


## 5. Define primary model settings ----------------------------

p_lag <- 4
s_lag <- 4
h <- 1

VARX_spec <- list(
  k = ncol(Y),
  s = s_lag
)


## 6. Define model-fitting function ----------------------------

fit_horizon <- function(h, p = 1, s = 1,
                        gran = c(25, 10)) {
  
  k <- ncol(Y)
  m <- ncol(YZ) - k
  
  fit <- function(data, struct, varx = NULL) {
    
    args <- list(
      Y = data,
      p = p,
      struct = struct,
      gran = gran,
      h = h,
      cv = "Rolling",
      T1 = T1,
      T2 = T2,
      verbose = FALSE
    )
    
    if (!is.null(varx)) {
      args$VARX <- varx
    }
    
    cv.BigVAR(do.call(constructModel, args))
  }
  
  
  ## Fit four models
  
  fits <- list(
    "VAR-L Basic" = fit(Y, "Basic"),
    
    "VAR-L OwnOther" = fit(Y, "OwnOther"),
    
    "VARX-L Basic" = fit(
      YZ, "Basic",
      list(k = k, s = s)
    ),
    
    "VARX-L OwnOther" = fit(
      YZ, "OwnOther",
      list(k = k, s = s)
    )
  )
  
  
  ## Check coefficient dimensions
  
  stopifnot(
    ncol(fits[["VAR-L Basic"]]@betaPred) - 1 == k * p,
    
    ncol(fits[["VARX-L Basic"]]@betaPred) - 1 ==
      k * p + m * s
  )
  
  
  ##Create evaluation table
  
  table <- do.call(rbind, lapply(names(fits), function(nm) {
    
    r <- fits[[nm]]
    
    data.frame(
      Lags_Y = p,
      Lags_X = if (grepl("VARX", nm)) s else 0,
      Horizon = h,
      Model = nm,
      Lambda = r@OptimalLambda,
      OOS_MSFE = mean(r@OOSMSFE),
      Rel_to_Mean = mean(r@OOSMSFE) / mean(r@MeanMSFE),
      Rel_to_RW = mean(r@OOSMSFE) / mean(r@RWMSFE),
      Sparsity = mean(r@betaPred[, -1] == 0),
      At_Lower_Edge =
        r@OptimalLambda <= min(r@LambdaGrid) * 1.001,
      At_Upper_Edge =
        r@OptimalLambda >= max(r@LambdaGrid) / 1.001
    )
  }))
  
  
  ##Paired loss differencefor VAR-L Basic vs VARX-L Basic
  
  d <- fits[["VAR-L Basic"]]@OOSMSFE -
    fits[["VARX-L Basic"]]@OOSMSFE
  
  gap <- data.frame(
    Lags_Y = p,
    Lags_X = s,
    Horizon = h,
    Gap = mean(d),
    SE = sd(d) / sqrt(length(d))
  )
  
  
  return(list(
    table = table,
    gap = gap,
    fits = fits
  ))
}


## 7. Fit the four primary models -------------------------------

pre_covid_results <- fit_horizon(
  h = h,
  p = p_lag,
  s = s_lag,
  gran = c(25, 10)
)


##8. Display results

cat("\nPre-COVID Model Evaluation\n")

print(pre_covid_results$table)

cat("\nPre-COVID Paired Loss Difference\n")

print(pre_covid_results$gap)


