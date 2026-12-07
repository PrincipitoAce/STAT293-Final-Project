source("00_requirements.R")
set.seed(92129)
## identify and retrieve data
series <- c(
  ## endogenous variables
  white = "LNS14000003",
  black = "LNS14000006",
  hispanic = "LNS14000009",
  asian = "LNS14032183",
  
  ## exo variables
  epu = "USEPUINDXM",
  cpi = "CPIAUCSL",
  fed_funds = "FEDFUNDS",
  labor_force = "CIVPART",
  payrolls = "PAYEMS",
  job_openings = "JTSJOL",
  consumer_sentiment = "UMCSENT"
)

## specify the observation period
start_date <- as.Date("2003-01-01")
end_date   <- as.Date("2024-12-31") # We change if we want later observations

## downloading the data

raw_fred <- tq_get(
  x = unname(series),
  get = "economic.data",
  from = start_date,
  to = end_date
)

name_key <- tibble(symbol = unname(series), variable = names(series))

wide_data <- raw_fred %>%
  dplyr::left_join(name_key, by = "symbol") %>%
  dplyr::select(date, variable, price) %>%
  tidyr::pivot_wider(names_from = variable, values_from = price) %>%
  dplyr::arrange(date)