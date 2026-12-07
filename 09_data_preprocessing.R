source("00_requirements.R")
source("08_data_loading.R")


## Checking for missing values

## create a sequence of expected monthly observations
expected_dates <- seq.Date(
  start_date,
  as.Date(format(end_date, "%Y-%m-01")),
  by = "month"
)

## retain every expected month to identify missing observations
data <- tibble(date = expected_dates) %>%
  dplyr::left_join(wide_data, by = "date")

## check the number of expected and observed months
cat("Expected months:", length(expected_dates), "\n")
cat("Rows in aligned data:", nrow(data), "\n")

## Count missing observations for each variable.
print(colSums(is.na(data)))

## identify dates with missing observations in any series
print(data %>%
        dplyr::filter(if_any(all_of(names(series)), is.na)))


## Visualizing unemployment rates

## Plot monthly unemployment rates across the four demographic groups
data %>%
  dplyr::select(date, white, black, hispanic, asian) %>%
  tidyr::pivot_longer(
    cols = -date,
    names_to = "group",
    values_to = "unemployment_rate"
  ) %>%
  ggplot(aes(x = date, y = unemployment_rate, color = group)) +
  geom_line(na.rm = TRUE) +
  labs(
    title = "Monthly unemployment rates by race/ethnicity",
    x = "Date",
    y = "Unemployment rate (%)",
    color = "Group"
  )


## Preparing model data

## Select the four unemployment rates and seven economic predictors.
## Remove observations with missing values and arrange chronologically.
model_data <- data %>%
  dplyr::select(
    date,
    asian,
    black,
    hispanic,
    white,
    epu,
    cpi,
    fed_funds,
    labor_force,
    payrolls,
    job_openings,
    consumer_sentiment
  ) %>%
  tidyr::drop_na() %>%
  dplyr::arrange(date)


## Examine the dataset
dim(model_data)
head(model_data)
tail(model_data)

cat("Number of observations:", nrow(model_data), "\n")
cat("First observation:", as.character(min(model_data$date)), "\n")
cat("Last observation:", as.character(max(model_data$date)), "\n")




## Transform economic predictors to allow for regularization

## EPU: Natural logarithm.
## CPI, payrolls, and job openings: 100 times the first difference of the natural logarithapproximate percentage changes
## Federal funds rate, labor force participation, and consumer sentiment: First differences
##Unemployment rates are retained in levels

model_data <- model_data %>%
  dplyr::mutate(
    epu = log(epu),
    cpi = 100 * c(NA, diff(log(cpi))),
    fed_funds = c(NA, diff(fed_funds)),
    labor_force = c(NA, diff(labor_force)),
    payrolls = 100 * c(NA, diff(log(payrolls))),
    job_openings = 100 * c(NA, diff(log(job_openings))),
    consumer_sentiment = c(NA, diff(consumer_sentiment))
  ) %>%
  tidyr::drop_na()


## Constructing endogenous and exogenous variables 

## Endogenous variables: Four unemployment rates
Y <- as.matrix(model_data[, c(
  "asian",
  "black",
  "hispanic",
  "white"
)])

# Exogenous variables: Seven economic indicators
X <- as.matrix(model_data[, c(
  "epu",
  "cpi",
  "fed_funds",
  "labor_force",
  "payrolls",
  "job_openings",
  "consumer_sentiment"
)])


## Standardizing vars

# Standardize endogenous and exogenous variables
Y <- scale(Y)
X <- scale(X)

# Combine endogenous and exogenous variables for BigVAR
YZ <- cbind(Y, X)


##Rolling cross-validation settings 

# Define the sample size and rolling cross-validation divisions
T <- nrow(Y)
T1 <- floor(T / 3)
T2 <- floor(2 * T / 3)


## VARX specification 

## k = number of endogenous variables
## s = number of exogenous lags
VARX_spec <- list(k = 4, s = 4)


## Final data check

## Check dimensions of the model matrices
cat("Endogenous variables (Y):", dim(Y), "\n")
cat("Exogenous variables (X):", dim(X), "\n")
cat("Combined matrix (YZ):", dim(YZ), "\n")

## Check variable names
print(colnames(YZ))

# Confirm no missing values remain
stopifnot(
  !anyNA(Y),
  !anyNA(X),
  !anyNA(YZ)
)
