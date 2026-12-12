
# ============================================================
# DATA 607 - Final Project
# Mortgage Interest Rates and U.S. Housing Prices
# Author: Mohd Afwan Shaikh
# Phase 2: Scrub (OSEMN Framework)
# ============================================================

library(tidyverse)
library(lubridate)

# 1. Load raw datasets ---------------------------------------

mortgage_raw <- read_csv(
  "data/raw/mortgage_rates.csv",
  show_col_types = FALSE
)

cpi_raw <- read_csv(
  "data/raw/consumer_price_index.csv",
  show_col_types = FALSE
)

unemployment_raw <- read_csv(
  "data/raw/unemployment_rate.csv",
  show_col_types = FALSE
)

housing_starts_raw <- read_csv(
  "data/raw/housing_starts.csv",
  show_col_types = FALSE
)

zillow_raw <- read_csv(
  "data/raw/zillow_us_home_values.csv",
  show_col_types = FALSE
)

# 2. Inspect missing observations ---------------------------

cat("\nMissing CPI observations:\n")

print(
  cpi_raw |>
    filter(is.na(value))
)

cat("\nMissing unemployment observations:\n")

print(
  unemployment_raw |>
    filter(is.na(value))
)

# 3. Convert weekly mortgage rates to monthly averages ------

mortgage_monthly <- mortgage_raw |>
  mutate(date = floor_date(date, "month")) |>
  group_by(date) |>
  summarise(
    mortgage_rate = mean(value, na.rm = TRUE),
    mortgage_observations = sum(!is.na(value)),
    .groups = "drop"
  )

# 4. Standardize monthly economic datasets ------------------

cpi_monthly <- cpi_raw |>
  transmute(
    date = floor_date(date, "month"),
    cpi = value
  )

unemployment_monthly <- unemployment_raw |>
  transmute(
    date = floor_date(date, "month"),
    unemployment_rate = value
  )

housing_starts_monthly <- housing_starts_raw |>
  transmute(
    date = floor_date(date, "month"),
    housing_starts = value
  )

zillow_monthly <- zillow_raw |>
  transmute(
    date = floor_date(date, "month"),
    home_value = home_value
  )

# 5. Validate unique monthly dates --------------------------

monthly_datasets <- list(
  mortgage = mortgage_monthly,
  cpi = cpi_monthly,
  unemployment = unemployment_monthly,
  housing_starts = housing_starts_monthly,
  zillow = zillow_monthly
)

for (dataset_name in names(monthly_datasets)) {
  
  current_data <- monthly_datasets[[dataset_name]]
  
  stopifnot(
    !anyNA(current_data$date),
    !anyDuplicated(current_data$date)
  )
  
  cat("Validated:", dataset_name, "\n")
}

# 6. Merge datasets -----------------------------------------

housing_data <- zillow_monthly |>
  left_join(mortgage_monthly, by = "date") |>
  left_join(cpi_monthly, by = "date") |>
  left_join(unemployment_monthly, by = "date") |>
  left_join(housing_starts_monthly, by = "date") |>
  arrange(date)

# 7. Validate monthly coverage ------------------------------

expected_dates <- seq.Date(
  from = as.Date("2000-03-01"),
  to = as.Date("2025-12-01"),
  by = "month"
)

stopifnot(
  nrow(housing_data) == 310,
  !anyDuplicated(housing_data$date),
  identical(housing_data$date, expected_dates)
)

# 8. Record missing values before interpolation -------------

missing_before <- housing_data |>
  summarise(across(everything(), ~ sum(is.na(.x)))) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_before"
  )

cat("\nMissing values before cleaning:\n")
print(missing_before)

# 9. Handle missing economic observations -------------------

interpolate_missing <- function(x) {
  
  if (!anyNA(x)) {
    return(x)
  }
  
  observed <- which(!is.na(x))
  
  approx(
    x = observed,
    y = x[observed],
    xout = seq_along(x),
    method = "linear",
    rule = 1
  )$y
}

housing_data <- housing_data |>
  mutate(
    cpi_imputed = is.na(cpi),
    unemployment_imputed = is.na(unemployment_rate),
    cpi = interpolate_missing(cpi),
    unemployment_rate = interpolate_missing(
      unemployment_rate
    )
  )

stopifnot(
  !anyNA(housing_data$cpi),
  !anyNA(housing_data$unemployment_rate),
  !anyNA(housing_data$home_value),
  !anyNA(housing_data$mortgage_rate),
  !anyNA(housing_data$housing_starts)
)

# 10. Create analytical variables ---------------------------

housing_data <- housing_data |>
  mutate(
    
    year = year(date),
    
    month = month(date),
    
    # Monthly home value growth (%)
    home_growth_mom = (
      home_value / lag(home_value) - 1
    ) * 100,
    
    # Annual home value growth (%)
    home_growth_yoy = (
      home_value / lag(home_value, 12) - 1
    ) * 100,
    
    # Mortgage rate change (percentage points)
    mortgage_change_mom =
      mortgage_rate - lag(mortgage_rate),
    
    mortgage_change_yoy =
      mortgage_rate - lag(mortgage_rate, 12),
    
    # Annual inflation rate (%)
    inflation_yoy = (
      cpi / lag(cpi, 12) - 1
    ) * 100,
    
    # Housing starts annual growth (%)
    housing_starts_growth_yoy = (
      housing_starts / lag(housing_starts, 12) - 1
    ) * 100,
    
    # Inflation-adjusted home value in Dec 2025 dollars
    real_home_value =
      home_value * last(cpi) / cpi,
    
    # Inflation-adjusted annual home value growth
    real_home_growth_yoy = (
      real_home_value / lag(real_home_value, 12) - 1
    ) * 100,
    
    # Lagged mortgage rates
    mortgage_lag_1 = lag(mortgage_rate, 1),
    mortgage_lag_3 = lag(mortgage_rate, 3),
    mortgage_lag_6 = lag(mortgage_rate, 6),
    mortgage_lag_12 = lag(mortgage_rate, 12),
    
    # Lagged mortgage rate changes
    mortgage_change_lag_1 =
      lag(mortgage_change_mom, 1),
    
    mortgage_change_lag_3 =
      lag(mortgage_change_mom, 3),
    
    mortgage_change_lag_6 =
      lag(mortgage_change_mom, 6),
    
    mortgage_change_lag_12 =
      lag(mortgage_change_mom, 12)
  )

# 11. Create economic period categories ---------------------

housing_data <- housing_data |>
  mutate(
    economic_period = case_when(
      year <= 2006 ~ "Pre-Housing Crisis",
      year <= 2009 ~ "Housing Crisis",
      year <= 2019 ~ "Post-Crisis Recovery",
      year <= 2021 ~ "Pandemic Period",
      TRUE ~ "Post-Pandemic Period"
    )
  )

# 12. Save processed datasets -------------------------------

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "data/results",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  housing_data,
  "data/processed/housing_economic_data.csv"
)

write_csv(
  mortgage_monthly,
  "data/processed/mortgage_rates_monthly.csv"
)

# 13. Generate data quality report --------------------------

quality_report <- housing_data |>
  summarise(
    across(everything(), ~ sum(is.na(.x)))
  ) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_values"
  )

write_csv(
  quality_report,
  "data/results/data_quality_report.csv"
)

imputation_report <- housing_data |>
  filter(cpi_imputed | unemployment_imputed) |>
  select(
    date,
    cpi,
    cpi_imputed,
    unemployment_rate,
    unemployment_imputed
  )

write_csv(
  imputation_report,
  "data/results/imputation_report.csv"
)

# 14. Display preprocessing results -------------------------

cat("\n========================================\n")
cat("DATA PREPROCESSING SUMMARY\n")
cat("========================================\n")

cat("Total monthly observations:",
    nrow(housing_data), "\n")

cat("Total variables:",
    ncol(housing_data), "\n")

cat("Start date:",
    as.character(min(housing_data$date)), "\n")

cat("End date:",
    as.character(max(housing_data$date)), "\n")

cat("\nImputed observations:\n")
print(imputation_report)

cat("\nData quality report:\n")
print(quality_report, n = Inf)

cat("\nEconomic period distribution:\n")

print(
  housing_data |>
    count(economic_period)
)

cat("\nFirst six processed observations:\n")
print(head(housing_data), width = Inf)

cat("\nLast six processed observations:\n")
print(tail(housing_data), width = Inf)

cat("\nData preprocessing completed successfully!\n")
