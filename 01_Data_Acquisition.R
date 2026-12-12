
# ============================================================
# DATA 607 - Final Project
# Mortgage Interest Rates and U.S. Housing Prices
# Author: Mohd Afwan Shaikh
# Phase 1: Obtain (OSEMN Framework)
# ============================================================

library(tidyverse)
library(fredr)
library(lubridate)

# 1. Configure environment -----------------------------------

readRenviron(".Renviron")

api_key <- Sys.getenv("FRED_API_KEY")

if (!nzchar(api_key)) {
  stop("FRED API key not found.")
}

fredr_set_key(api_key)

start_date <- as.Date("2000-01-01")
end_date <- as.Date("2025-12-31")

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("data/results", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# 2. Download FRED economic datasets -------------------------

fred_series <- c(
  mortgage_rates = "MORTGAGE30US",
  consumer_price_index = "CPIAUCSL",
  unemployment_rate = "UNRATE",
  housing_starts = "HOUST"
)

acquisition_summary <- tibble()

for (dataset_name in names(fred_series)) {
  
  series_id <- fred_series[[dataset_name]]
  
  cat("\nDownloading:", dataset_name, "\n")
  
  fred_data <- fredr(
    series_id = series_id,
    observation_start = start_date,
    observation_end = end_date
  )
  
  # Validate downloaded data
  stopifnot(
    is.data.frame(fred_data),
    nrow(fred_data) > 0,
    all(c("date", "value") %in% names(fred_data))
  )
  
  file_path <- file.path(
    "data/raw",
    paste0(dataset_name, ".csv")
  )
  
  write_csv(fred_data, file_path)
  
  acquisition_summary <- bind_rows(
    acquisition_summary,
    tibble(
      dataset = dataset_name,
      source = "FRED API",
      records = nrow(fred_data),
      start_date = min(fred_data$date),
      end_date = max(fred_data$date),
      missing_values = sum(is.na(fred_data$value))
    )
  )
  
  cat("Saved:", file_path, "\n")
  cat("Records:", nrow(fred_data), "\n")
}

# 3. Download Zillow Housing Value Index ---------------------

cat("\nDownloading Zillow housing data...\n")

zillow_url <- paste0(
  "https://files.zillowstatic.com/research/public_csvs/zhvi/",
  "Metro_zhvi_uc_sfrcondo_tier_0.33_0.67_sm_sa_month.csv"
)

zillow_path <- "data/raw/zillow_zhvi_metro.csv"

options(timeout = 300)

download_status <- download.file(
  url = zillow_url,
  destfile = zillow_path,
  mode = "wb",
  method = "libcurl"
)

stopifnot(download_status == 0)

zillow_raw <- read_csv(
  zillow_path,
  show_col_types = FALSE
)

cat("Zillow regions:", nrow(zillow_raw), "\n")
cat("Zillow columns:", ncol(zillow_raw), "\n")

# 4. Extract United States housing values --------------------

zillow_us <- zillow_raw |>
  filter(RegionName == "United States")

stopifnot(nrow(zillow_us) == 1)

zillow_us_long <- zillow_us |>
  select(matches("^\\d{4}-\\d{2}-\\d{2}$")) |>
  pivot_longer(
    cols = everything(),
    names_to = "date",
    values_to = "home_value"
  ) |>
  mutate(date = as.Date(date)) |>
  filter(
    date >= start_date,
    date <= end_date
  ) |>
  arrange(date)

stopifnot(nrow(zillow_us_long) > 0)

write_csv(
  zillow_us_long,
  "data/raw/zillow_us_home_values.csv"
)

acquisition_summary <- bind_rows(
  acquisition_summary,
  tibble(
    dataset = "zillow_us_home_values",
    source = "Zillow CSV",
    records = nrow(zillow_us_long),
    start_date = min(zillow_us_long$date),
    end_date = max(zillow_us_long$date),
    missing_values = sum(is.na(zillow_us_long$home_value))
  )
)

# 5. Save acquisition summary --------------------------------

write_csv(
  acquisition_summary,
  "data/results/acquisition_summary.csv"
)

# 6. Display results -----------------------------------------

cat("\n========================================\n")
cat("DATA ACQUISITION SUMMARY\n")
cat("========================================\n")

print(acquisition_summary, width = Inf)

cat("\nFirst six Zillow observations:\n")
print(head(zillow_us_long))

cat("\nLast six Zillow observations:\n")
print(tail(zillow_us_long))

cat("\nTotal records acquired:",
    sum(acquisition_summary$records), "\n")

cat("\nData acquisition completed successfully!\n")
