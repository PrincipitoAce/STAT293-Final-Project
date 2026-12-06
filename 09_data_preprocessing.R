source("00_Requirements.R")
source("01_data_loading.R")

############ Checking for missingness/completeness #################

expected_dates <- seq.Date(start_date, as.Date("2024-12-01"), by = "month")

# Explicitly retain every expected month, so an entirely missing date is visible
data <- tibble(date = expected_dates) %>%
  left_join(wide_data, by = "date")

cat("Expected months:", length(expected_dates), "\n")
cat("Rows in aligned data:", nrow(data), "\n")
print(colSums(is.na(data)))

# Inspect missing dates for any series
print(data %>% filter(if_any(all_of(names(series)), is.na)))


## unemployment rates by race/ethnicity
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


############ Preparing model data #################

# Select the four unemployment rates and four economic predictors
# Remove observations with missing values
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
    labor_force
  ) %>%
  tidyr::drop_na() %>%
  dplyr::arrange(date)

# Check the final dataset
dim(model_data)
head(model_data)
tail(model_data)

cat("Number of observations:", nrow(model_data), "\n")
cat("First observation:", as.character(min(model_data$date)), "\n")
cat("Last observation:", as.character(max(model_data$date)), "\n")

########## tranfrom and scale #############

model_data <- model_data %>%
  dplyr::mutate(
    cpi         = 100 * c(NA, diff(log(cpi))),   # monthly inflation, %
    fed_funds   = c(NA, diff(fed_funds)),
    labor_force = c(NA, diff(labor_force)),
    epu         = log(epu)
  ) %>%
  tidyr::drop_na()


###### construct endo and exo variables ###########

# Endogenous variables: unemployment rates
Y <- as.matrix(model_data[, c(
  "asian", "black", "hispanic", "white"
)])

# Exogenous variables: economic indicators
X <- as.matrix(model_data[, c(
  "epu", "cpi", "fed_funds", "labor_force"
)])

Y <- scale(Y)
X <- scale(X)
# Combined matrix for BigVAR
YZ <- cbind(Y, X)

# Rolling cross-validation settings
T <- nrow(Y)
T1 <- floor(T / 3)
T2 <- floor(2 * T / 3)

# VARX specification
VARX_spec <- list(k = 4, s = 1)
