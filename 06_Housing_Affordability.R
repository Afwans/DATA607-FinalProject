
# ============================================================
# DATA 607 - Final Project
# Mortgage Interest Rates and U.S. Housing Prices
# Author: Mohd Afwan Shaikh
# Phase 7: Housing Affordability Analysis
# ============================================================

library(tidyverse)
library(lubridate)
library(scales)

# 1. Load processed data -------------------------------------

housing_data <- read_csv(
  "data/processed/housing_economic_data.csv",
  show_col_types = FALSE
) |>
  arrange(date)

stopifnot(
  nrow(housing_data) == 310,
  !anyDuplicated(housing_data$date)
)

dir.create("figures", showWarnings = FALSE)

dir.create(
  "data/results",
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Mortgage assumptions -----------------------------------

down_payment_pct <- 0.20
loan_years <- 30
income_ratio <- 0.28

# Monthly principal and interest only.
# Excludes taxes, insurance, PMI and other costs.

# 3. Mortgage payment function ------------------------------

calculate_payment <- function(
    home_price,
    annual_rate,
    down_payment = 0.20,
    years = 30) {
  
  principal <- home_price * (1 - down_payment)
  
  monthly_rate <- annual_rate / 100 / 12
  
  number_payments <- years * 12
  
  ifelse(
    monthly_rate == 0,
    
    principal / number_payments,
    
    principal * monthly_rate /
      (1 - (1 + monthly_rate)^(-number_payments))
  )
}

# Validate mortgage calculation

stopifnot(
  abs(
    calculate_payment(100000, 0, 0, 30) -
      100000 / 360
  ) < 0.01,
  
  abs(
    calculate_payment(100000, 6, 0, 30) -
      599.55
  ) < 0.01
)

# 4. Calculate historical affordability ----------------------

affordability_data <- housing_data |>
  mutate(
    down_payment =
      home_value * down_payment_pct,
    
    loan_amount =
      home_value * (1 - down_payment_pct),
    
    monthly_payment = calculate_payment(
      home_value,
      mortgage_rate,
      down_payment_pct,
      loan_years
    ),
    
    annual_mortgage_payment =
      monthly_payment * 12,
    
    required_annual_income =
      annual_mortgage_payment / income_ratio,
    
    total_interest =
      monthly_payment * loan_years * 12 -
      loan_amount,
    
    real_monthly_payment =
      monthly_payment * last(cpi) / cpi,
    
    real_down_payment =
      down_payment * last(cpi) / cpi,
    
    payment_index =
      monthly_payment / first(monthly_payment) * 100,
    
    home_value_index =
      home_value / first(home_value) * 100,
    
    payment_growth_yoy =
      (monthly_payment / lag(monthly_payment, 12) - 1) *
      100
  )

stopifnot(
  all(is.finite(affordability_data$monthly_payment)),
  all(affordability_data$monthly_payment > 0)
)

write_csv(
  affordability_data,
  "data/processed/housing_affordability_data.csv"
)

# 5. Historical milestone comparison ------------------------

milestone_years <- c(
  2000, 2006, 2009, 2012,
  2019, 2020, 2021, 2022,
  2023, 2024, 2025
)

milestone_summary <- affordability_data |>
  filter(
    year(date) %in% milestone_years,
    month(date) == 12
  ) |>
  transmute(
    year = year(date),
    home_value,
    mortgage_rate,
    down_payment,
    monthly_payment,
    real_monthly_payment,
    required_annual_income,
    payment_index
  )

write_csv(
  milestone_summary,
  "data/results/affordability_milestones.csv"
)

# 6. Annual affordability summary ---------------------------

annual_affordability <- affordability_data |>
  group_by(year = year(date)) |>
  summarise(
    months = n(),
    
    average_home_value =
      mean(home_value),
    
    average_mortgage_rate =
      mean(mortgage_rate),
    
    average_monthly_payment =
      mean(monthly_payment),
    
    average_real_monthly_payment =
      mean(real_monthly_payment),
    
    average_required_income =
      mean(required_annual_income),
    
    .groups = "drop"
  )

write_csv(
  annual_affordability,
  "data/results/annual_affordability.csv"
)

# 7. Compare first and last observations ---------------------

start_data <- slice_head(
  affordability_data,
  n = 1
)

end_data <- slice_tail(
  affordability_data,
  n = 1
)

long_term_comparison <- tibble(
  metric = c(
    "Home value",
    "Mortgage rate",
    "Down payment",
    "Monthly mortgage payment",
    "Real monthly mortgage payment",
    "Required annual income"
  ),
  
  start_value = c(
    start_data$home_value,
    start_data$mortgage_rate,
    start_data$down_payment,
    start_data$monthly_payment,
    start_data$real_monthly_payment,
    start_data$required_annual_income
  ),
  
  end_value = c(
    end_data$home_value,
    end_data$mortgage_rate,
    end_data$down_payment,
    end_data$monthly_payment,
    end_data$real_monthly_payment,
    end_data$required_annual_income
  )
) |>
  mutate(
    absolute_change = end_value - start_value,
    
    percent_change =
      (end_value / start_value - 1) * 100
  )

write_csv(
  long_term_comparison,
  "data/results/affordability_long_term_comparison.csv"
)

# 8. Decompose payment changes: December 2019-2025 -----------

base_period <- affordability_data |>
  filter(date == as.Date("2019-12-01"))

final_period <- affordability_data |>
  filter(date == as.Date("2025-12-01"))

stopifnot(
  nrow(base_period) == 1,
  nrow(final_period) == 1
)

p0 <- base_period$home_value
p1 <- final_period$home_value

r0 <- base_period$mortgage_rate
r1 <- final_period$mortgage_rate

payment_00 <- calculate_payment(p0, r0)
payment_10 <- calculate_payment(p1, r0)
payment_01 <- calculate_payment(p0, r1)
payment_11 <- calculate_payment(p1, r1)

# Average both possible calculation orders.
# This is an arithmetic decomposition, not causal inference.

price_contribution <- (
  (payment_10 - payment_00) +
    (payment_11 - payment_01)
) / 2

rate_contribution <- (
  (payment_01 - payment_00) +
    (payment_11 - payment_10)
) / 2

total_change <- payment_11 - payment_00

stopifnot(
  abs(
    price_contribution +
      rate_contribution -
      total_change
  ) < 0.01
)

payment_decomposition <- tibble(
  component = c(
    "Home value change",
    "Mortgage rate change"
  ),
  
  contribution = c(
    price_contribution,
    rate_contribution
  ),
  
  percent_of_change = if (
    abs(total_change) > 0.01
  ) {
    contribution / total_change * 100
  } else {
    NA_real_
  }
)

write_csv(
  payment_decomposition,
  "data/results/mortgage_payment_decomposition.csv"
)

# 9. Mortgage rate scenario analysis -------------------------

reference_price <- end_data$home_value

scenario_data <- expand_grid(
  mortgage_rate = seq(2, 10, by = 0.5),
  down_payment_pct = c(0.10, 0.20, 0.30),
  loan_years = c(15, 30)
) |>
  mutate(
    home_value = reference_price,
    
    monthly_payment = calculate_payment(
      home_value,
      mortgage_rate,
      down_payment_pct,
      loan_years
    ),
    
    required_annual_income =
      monthly_payment * 12 / income_ratio,
    
    total_interest =
      monthly_payment * loan_years * 12 -
      home_value * (1 - down_payment_pct)
  )

write_csv(
  scenario_data,
  "data/results/mortgage_scenarios.csv"
)

# 10. Purchasing power analysis -----------------------------

# Hold the monthly principal-and-interest budget fixed.

monthly_budget <- 2000

purchasing_power <- tibble(
  mortgage_rate = seq(2, 10, by = 0.5)
) |>
  mutate(
    monthly_rate = mortgage_rate / 100 / 12,
    
    affordable_loan =
      monthly_budget *
      (1 - (1 + monthly_rate)^(-360)) /
      monthly_rate,
    
    affordable_home_value =
      affordable_loan / (1 - down_payment_pct)
  )

write_csv(
  purchasing_power,
  "data/results/mortgage_purchasing_power.csv"
)

# 11. Figure 17: Historical mortgage payments ----------------

payment_plot_data <- affordability_data |>
  select(
    date,
    monthly_payment,
    real_monthly_payment
  ) |>
  pivot_longer(
    cols = -date,
    names_to = "series",
    values_to = "payment"
  ) |>
  mutate(
    series = recode(
      series,
      monthly_payment = "Nominal payment",
      real_monthly_payment = "December 2025 dollars"
    )
  )

p17 <- ggplot(
  payment_plot_data,
  aes(date, payment, color = series)
) +
  geom_line(linewidth = 0.9) +
  scale_color_manual(
    values = c(
      "Nominal payment" = "#2563EB",
      "December 2025 dollars" = "#EA580C"
    )
  ) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title = "The Changing Monthly Cost of Homeownership",
    subtitle = "Typical U.S. home value, 20% down, 30-year mortgage",
    x = NULL,
    y = "Monthly principal and interest",
    color = NULL,
    caption = "Excludes taxes, insurance and other ownership costs."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(
  "figures/17_historical_mortgage_payments.png",
  p17,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 12. Figure 18: Housing value versus payment index ----------

index_plot_data <- affordability_data |>
  select(
    date,
    home_value_index,
    payment_index
  ) |>
  pivot_longer(
    cols = -date,
    names_to = "series",
    values_to = "index"
  ) |>
  mutate(
    series = recode(
      series,
      home_value_index = "Home value",
      payment_index = "Mortgage payment"
    )
  )

p18 <- ggplot(
  index_plot_data,
  aes(date, index, color = series)
) +
  geom_line(linewidth = 0.9) +
  geom_hline(
    yintercept = 100,
    linetype = "dashed",
    color = "gray50"
  ) +
  scale_color_manual(
    values = c(
      "Home value" = "#2563EB",
      "Mortgage payment" = "#EA580C"
    )
  ) +
  labs(
    title = "Housing Values versus Mortgage Payment Growth",
    subtitle = "Both series indexed to March 2000 = 100",
    x = NULL,
    y = "Index",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(
  "figures/18_home_value_payment_index.png",
  p18,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 13. Figure 19: Required annual income ----------------------

p19 <- ggplot(
  affordability_data,
  aes(date, required_annual_income)
) +
  geom_area(
    fill = "#2563EB",
    alpha = 0.12
  ) +
  geom_line(
    color = "#2563EB",
    linewidth = 0.9
  ) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title = "Illustrative Income Needed to Finance a Typical Home",
    subtitle = "Principal and interest limited to 28% of gross income",
    x = NULL,
    y = "Required annual income",
    caption = "Illustrative threshold, not an actual mortgage qualification rule."
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "figures/19_required_annual_income.png",
  p19,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 14. Figure 20: Mortgage rate scenarios ---------------------

p20 <- scenario_data |>
  filter(loan_years == 30) |>
  mutate(
    down_payment = percent(
      down_payment_pct,
      accuracy = 1
    )
  ) |>
  ggplot(
    aes(
      mortgage_rate,
      monthly_payment,
      color = down_payment
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_x_continuous(
    labels = label_number(suffix = "%")
  ) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title = "Mortgage Payments Under Different Interest Rates",
    subtitle = paste(
      "30-year mortgage; December 2025 home value:",
      dollar(reference_price)
    ),
    x = "Mortgage interest rate",
    y = "Monthly principal and interest",
    color = "Down payment"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(
  "figures/20_mortgage_rate_scenarios.png",
  p20,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 15. Figure 21: Purchasing power ----------------------------

p21 <- ggplot(
  purchasing_power,
  aes(mortgage_rate, affordable_home_value)
) +
  geom_line(
    color = "#059669",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#059669",
    size = 2
  ) +
  scale_x_continuous(
    labels = label_number(suffix = "%")
  ) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title = "How Interest Rates Change Home Purchasing Power",
    subtitle = "$2,000 monthly principal-and-interest budget",
    x = "Mortgage interest rate",
    y = "Illustrative affordable home value",
    caption = "Assumes 20% down and a 30-year fixed-rate mortgage."
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "figures/21_mortgage_purchasing_power.png",
  p21,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 16. Figure 22: Payment change decomposition ----------------

p22 <- ggplot(
  payment_decomposition,
  aes(
    reorder(component, contribution),
    contribution,
    fill = component
  )
) +
  geom_col(
    width = 0.6,
    show.legend = FALSE
  ) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Home value change" = "#2563EB",
      "Mortgage rate change" = "#EA580C"
    )
  ) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title = "What Changed Monthly Mortgage Payments?",
    subtitle = "December 2019 to December 2025",
    x = NULL,
    y = "Contribution to monthly payment change",
    caption = "Arithmetic decomposition; not causal estimates."
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "figures/22_payment_change_decomposition.png",
  p22,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 17. Display results ----------------------------------------

cat("\n========================================\n")
cat("HOUSING AFFORDABILITY SUMMARY\n")
cat("========================================\n")

cat("\nMonthly observations:", nrow(affordability_data))

cat("\n\nMortgage assumptions:\n")
cat("Down payment: 20%\n")
cat("Loan term: 30 years\n")
cat("Income threshold: 28%\n")

cat("\nHistorical milestones:\n")
print(milestone_summary, n = Inf, width = Inf)

cat("\nLong-term comparison:\n")
print(long_term_comparison, n = Inf, width = Inf)

cat("\nDecember 2019 monthly payment:",
    dollar(payment_00), "\n")

cat("December 2025 monthly payment:",
    dollar(payment_11), "\n")

cat("Total monthly payment change:",
    dollar(total_change), "\n")

cat("\nPayment change decomposition:\n")
print(payment_decomposition, width = Inf)

cat("\nMortgage rate scenarios (20% down, 30 years):\n")

print(
  scenario_data |>
    filter(
      down_payment_pct == 0.20,
      loan_years == 30
    ),
  n = Inf,
  width = Inf
)

cat("\nPurchasing power:\n")
print(purchasing_power, n = Inf, width = Inf)

cat("\nHighest nominal monthly payment:\n")

print(
  affordability_data |>
    slice_max(
      monthly_payment,
      n = 1,
      with_ties = FALSE
    ) |>
    select(
      date,
      home_value,
      mortgage_rate,
      monthly_payment
    ),
  width = Inf
)

cat("\nHighest inflation-adjusted monthly payment:\n")

print(
  affordability_data |>
    slice_max(
      real_monthly_payment,
      n = 1,
      with_ties = FALSE
    ) |>
    select(
      date,
      real_monthly_payment
    ),
  width = Inf
)

cat("\nGenerated figures:\n")

print(
  list.files(
    "figures",
    pattern = "^[0-9]{2}_.*\\.png$"
  )
)

cat("\nHousing affordability analysis completed successfully!\n")
