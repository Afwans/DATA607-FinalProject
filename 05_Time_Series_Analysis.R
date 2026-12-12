
# ============================================================
# DATA 607 - Final Project
# Mortgage Interest Rates and U.S. Housing Prices
# Author: Mohd Afwan Shaikh
# Phase 6: Time-Series and Lag Analysis
# ============================================================

library(tidyverse)
library(lubridate)
library(lmtest)
library(sandwich)
library(tseries)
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

# 2. Prepare time-series variables --------------------------

housing_data <- housing_data |>
  mutate(
    home_growth_lag_1 = lag(home_growth_mom),
    
    inflation_mom =
      (cpi / lag(cpi) - 1) * 100,
    
    unemployment_change_mom =
      unemployment_rate - lag(unemployment_rate),
    
    housing_starts_growth_mom =
      (housing_starts / lag(housing_starts) - 1) * 100
  )

# Create mortgage change lags from 0 to 12 months

for (h in 0:12) {
  
  housing_data[[paste0("rate_lag_", h)]] <-
    dplyr::lag(
      housing_data$mortgage_change_mom,
      n = h
    )
}

lag_variables <- paste0("rate_lag_", 0:12)

# Use the same observations for every lag model

lag_data <- housing_data |>
  drop_na(
    home_growth_mom,
    home_growth_lag_1,
    inflation_mom,
    unemployment_change_mom,
    housing_starts_growth_mom,
    all_of(lag_variables)
  )

stopifnot(
  nrow(lag_data) == 297,
  !anyDuplicated(lag_data$date)
)

cat(
  "\nCommon lag analysis sample:",
  nrow(lag_data),
  "observations\n"
)

cat(
  "Start date:",
  as.character(min(lag_data$date)),
  "\n"
)

cat(
  "End date:",
  as.character(max(lag_data$date)),
  "\n"
)

# 3. Stationarity tests -------------------------------------

stationarity_variables <- c(
  "home_value",
  "mortgage_rate",
  "home_growth_mom",
  "mortgage_change_mom",
  "home_growth_yoy",
  "mortgage_change_yoy"
)

stationarity_results <- map_dfr(
  stationarity_variables,
  function(variable_name) {
    
    values <- na.omit(
      housing_data[[variable_name]]
    )
    
    adf <- adf.test(values)
    
    kpss <- kpss.test(
      values,
      null = "Level"
    )
    
    tibble(
      variable = variable_name,
      observations = length(values),
      adf_statistic = unname(adf$statistic),
      adf_p_value = adf$p.value,
      kpss_statistic = unname(kpss$statistic),
      kpss_p_value = kpss$p.value,
      adf_reject_unit_root = adf$p.value < 0.05,
      kpss_reject_stationarity = kpss$p.value < 0.05
    )
  }
)

write_csv(
  stationarity_results,
  "data/results/stationarity_tests.csv"
)

# 4. Lagged correlation analysis ----------------------------

lag_correlations <- map_dfr(
  0:12,
  function(h) {
    
    rate_variable <- paste0("rate_lag_", h)
    
    tibble(
      lag_months = h,
      observations = nrow(lag_data),
      
      pearson_correlation = cor(
        lag_data[[rate_variable]],
        lag_data$home_growth_mom
      ),
      
      spearman_correlation = cor(
        lag_data[[rate_variable]],
        lag_data$home_growth_mom,
        method = "spearman"
      )
    )
  }
)

write_csv(
  lag_correlations,
  "data/results/lag_correlations.csv"
)

# 5. Robust coefficient extraction --------------------------

extract_robust <- function(
    fitted_model,
    term_name,
    hac_lag = 12) {
  
  covariance <- NeweyWest(
    fitted_model,
    lag = hac_lag,
    prewhite = FALSE,
    adjust = TRUE
  )
  
  result <- coeftest(
    fitted_model,
    vcov. = covariance
  )
  
  estimate <- unname(result[term_name, 1])
  std_error <- unname(result[term_name, 2])
  
  critical_value <- qt(
    0.975,
    df = df.residual(fitted_model)
  )
  
  tibble(
    estimate = estimate,
    std_error = std_error,
    p_value = unname(result[term_name, 4]),
    conf_low =
      estimate - critical_value * std_error,
    conf_high =
      estimate + critical_value * std_error
  )
}

# 6. Individual lag regression models -----------------------

lag_model_results <- map_dfr(
  0:12,
  function(h) {
    
    rate_variable <- paste0("rate_lag_", h)
    
    model_formula <- reformulate(
      c(
        rate_variable,
        "home_growth_lag_1",
        "inflation_mom",
        "unemployment_change_mom",
        "housing_starts_growth_mom"
      ),
      response = "home_growth_mom"
    )
    
    fitted_model <- lm(
      model_formula,
      data = lag_data
    )
    
    extract_robust(
      fitted_model,
      rate_variable
    ) |>
      mutate(
        lag_months = h,
        observations = nobs(fitted_model),
        r_squared = summary(fitted_model)$r.squared,
        adjusted_r_squared =
          summary(fitted_model)$adj.r.squared,
        aic = AIC(fitted_model),
        bic = BIC(fitted_model)
      )
  }
)

# Correct for testing multiple lag specifications

lag_model_results <- lag_model_results |>
  mutate(
    adjusted_p_value = p.adjust(
      p_value,
      method = "holm"
    ),
    significant_raw = p_value < 0.05,
    significant_adjusted = adjusted_p_value < 0.05
  ) |>
  select(
    lag_months,
    everything()
  )

write_csv(
  lag_model_results,
  "data/results/lag_regression_results.csv"
)

# 7. Distributed lag model ----------------------------------

# Include current and previous 12 months of mortgage changes

distributed_formula <- reformulate(
  c(
    lag_variables,
    "home_growth_lag_1",
    "inflation_mom",
    "unemployment_change_mom",
    "housing_starts_growth_mom"
  ),
  response = "home_growth_mom"
)

distributed_model <- lm(
  distributed_formula,
  data = lag_data
)

distributed_covariance <- NeweyWest(
  distributed_model,
  lag = 12,
  prewhite = FALSE,
  adjust = TRUE
)

distributed_results <- map_dfr(
  0:12,
  function(h) {
    
    extract_robust(
      distributed_model,
      paste0("rate_lag_", h)
    ) |>
      mutate(lag_months = h)
  }
) |>
  mutate(
    adjusted_p_value = p.adjust(
      p_value,
      method = "holm"
    )
  ) |>
  select(
    lag_months,
    everything()
  )

write_csv(
  distributed_results,
  "data/results/distributed_lag_results.csv"
)

# 8. Joint significance test --------------------------------

# Test whether all 13 mortgage coefficients equal zero

mortgage_coefficients <- coef(
  distributed_model
)[lag_variables]

mortgage_covariance <- distributed_covariance[
  lag_variables,
  lag_variables
]

wald_statistic <- as.numeric(
  t(mortgage_coefficients) %*%
    solve(mortgage_covariance) %*%
    mortgage_coefficients
)

joint_test <- tibble(
  test = "Joint HAC Wald test",
  statistic = wald_statistic,
  degrees_of_freedom = length(lag_variables),
  p_value = pchisq(
    wald_statistic,
    df = length(lag_variables),
    lower.tail = FALSE
  )
)

write_csv(
  joint_test,
  "data/results/distributed_lag_joint_test.csv"
)

# 9. Sum of distributed lag coefficients --------------------

coefficient_sum <- sum(
  mortgage_coefficients
)

sum_std_error <- sqrt(
  sum(mortgage_covariance)
)

critical_value <- qt(
  0.975,
  df = df.residual(distributed_model)
)

coefficient_sum_results <- tibble(
  estimate = coefficient_sum,
  std_error = sum_std_error,
  
  conf_low =
    coefficient_sum -
    critical_value * sum_std_error,
  
  conf_high =
    coefficient_sum +
    critical_value * sum_std_error,
  
  p_value = 2 * pt(
    -abs(coefficient_sum / sum_std_error),
    df = df.residual(distributed_model)
  )
)

write_csv(
  coefficient_sum_results,
  "data/results/distributed_lag_coefficient_sum.csv"
)

# 10. Chronological train-test evaluation --------------------

# Hold out 2022-2025
# Use actual prior-month growth and current economic controls.
# This is conditional one-step evaluation, not a live forecast.

training_data <- lag_data |>
  filter(date < as.Date("2022-01-01"))

testing_data <- lag_data |>
  filter(date >= as.Date("2022-01-01"))

# Baseline model without mortgage rates

baseline_model <- lm(
  home_growth_mom ~
    home_growth_lag_1 +
    inflation_mom +
    unemployment_change_mom +
    housing_starts_growth_mom,
  data = training_data
)

# Extended model with mortgage rate lags

extended_model <- lm(
  distributed_formula,
  data = training_data
)

prediction_data <- testing_data |>
  transmute(
    date,
    actual = home_growth_mom,
    
    persistence_prediction = home_growth_lag_1,
    
    baseline_prediction = predict(
      baseline_model,
      newdata = testing_data
    ),
    
    mortgage_prediction = predict(
      extended_model,
      newdata = testing_data
    )
  )

prediction_metrics <- prediction_data |>
  pivot_longer(
    cols = ends_with("_prediction"),
    names_to = "model",
    values_to = "prediction"
  ) |>
  group_by(model) |>
  summarise(
    observations = n(),
    
    rmse = sqrt(
      mean((actual - prediction)^2)
    ),
    
    mae = mean(
      abs(actual - prediction)
    ),
    
    .groups = "drop"
  )

write_csv(
  prediction_data,
  "data/results/time_series_predictions.csv"
)

write_csv(
  prediction_metrics,
  "data/results/time_series_prediction_metrics.csv"
)

# 11. Figure 13: Lag correlations ---------------------------

p13 <- ggplot(
  lag_correlations,
  aes(
    lag_months,
    pearson_correlation
  )
) +
  geom_col(
    fill = "#2563EB",
    width = 0.7
  ) +
  geom_hline(
    yintercept = 0,
    color = "gray40"
  ) +
  scale_x_continuous(
    breaks = 0:12
  ) +
  labs(
    title = "Mortgage Rate Changes and Subsequent Housing Growth",
    subtitle = "Monthly Pearson correlations at lags of 0-12 months",
    x = "Mortgage rate change lag (months)",
    y = "Correlation",
    caption = "Common analytical sample; descriptive associations."
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "figures/13_lag_correlations.png",
  p13,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 12. Figure 14: Individual lag coefficients ----------------

p14 <- ggplot(
  lag_model_results,
  aes(lag_months, estimate)
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray40"
  ) +
  geom_errorbar(
    aes(
      ymin = conf_low,
      ymax = conf_high
    ),
    width = 0.2,
    color = "#64748B"
  ) +
  geom_point(
    aes(color = significant_adjusted),
    size = 3
  ) +
  scale_color_manual(
    values = c(
      "TRUE" = "#059669",
      "FALSE" = "#2563EB"
    )
  ) +
  scale_x_continuous(
    breaks = 0:12
  ) +
  labs(
    title = "Mortgage Rate Associations Across Time Lags",
    subtitle = "Separate controlled regressions with HAC confidence intervals",
    x = "Mortgage rate change lag (months)",
    y = "Estimated coefficient",
    color = "Holm-adjusted significance",
    caption = "Intervals are pointwise 95% confidence intervals."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(
  "figures/14_lag_regression_coefficients.png",
  p14,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 13. Figure 15: Distributed lag coefficients ---------------

p15 <- ggplot(
  distributed_results,
  aes(lag_months, estimate)
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray40"
  ) +
  geom_errorbar(
    aes(
      ymin = conf_low,
      ymax = conf_high
    ),
    width = 0.2,
    color = "#64748B"
  ) +
  geom_line(
    color = "#7C3AED",
    linewidth = 0.8
  ) +
  geom_point(
    color = "#7C3AED",
    size = 3
  ) +
  scale_x_continuous(
    breaks = 0:12
  ) +
  labs(
    title = "Distributed Lag Model",
    subtitle = "Current and lagged mortgage changes estimated jointly",
    x = "Lag in months",
    y = "Estimated coefficient",
    caption = "Pointwise 95% HAC confidence intervals."
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "figures/15_distributed_lag_model.png",
  p15,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 14. Figure 16: Chronological evaluation --------------------

evaluation_plot_data <- prediction_data |>
  pivot_longer(
    cols = -date,
    names_to = "series",
    values_to = "growth"
  ) |>
  mutate(
    series = recode(
      series,
      actual = "Actual",
      persistence_prediction = "Persistence",
      baseline_prediction = "Economic baseline",
      mortgage_prediction = "Mortgage lag model"
    )
  )

p16 <- ggplot(
  evaluation_plot_data,
  aes(
    date,
    growth,
    color = series
  )
) +
  geom_line(linewidth = 0.85) +
  scale_color_manual(
    values = c(
      "Actual" = "#172033",
      "Persistence" = "#94A3B8",
      "Economic baseline" = "#2563EB",
      "Mortgage lag model" = "#EA580C"
    )
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%")
  ) +
  labs(
    title = "Out-of-Sample Housing Growth Evaluation",
    subtitle = "Training before 2022; evaluation during 2022-2025",
    x = NULL,
    y = "Monthly home value growth",
    color = NULL,
    caption = "Conditional predictions using observed economic variables."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(
  "figures/16_time_series_evaluation.png",
  p16,
  width = 12,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 15. Residual diagnostic tests ------------------------------

distributed_bg <- bgtest(
  distributed_model,
  order = 12
)

distributed_bp <- bptest(
  distributed_model
)

distributed_diagnostics <- tibble(
  test = c(
    "Breusch-Godfrey",
    "Breusch-Pagan"
  ),
  
  statistic = c(
    unname(distributed_bg$statistic),
    unname(distributed_bp$statistic)
  ),
  
  p_value = c(
    distributed_bg$p.value,
    distributed_bp$p.value
  )
)

write_csv(
  distributed_diagnostics,
  "data/results/time_series_diagnostics.csv"
)

# 16. Display results ---------------------------------------

cat("\n========================================\n")
cat("TIME-SERIES ANALYSIS SUMMARY\n")
cat("========================================\n")

cat("\nStationarity tests:\n")
print(stationarity_results, n = Inf, width = Inf)

cat("\nLag correlations:\n")
print(lag_correlations, n = Inf, width = Inf)

cat("\nIndividual lag regressions:\n")
print(lag_model_results, n = Inf, width = Inf)

cat("\nDistributed lag results:\n")
print(distributed_results, n = Inf, width = Inf)

cat("\nJoint significance test:\n")
print(joint_test, width = Inf)

cat("\nSum of distributed lag coefficients:\n")
print(coefficient_sum_results, width = Inf)

cat("\nTraining observations:", nrow(training_data))
cat("\nTesting observations:", nrow(testing_data))

cat("\n\nChronological prediction metrics:\n")
print(prediction_metrics, width = Inf)

cat("\nDistributed model diagnostics:\n")
print(distributed_diagnostics, width = Inf)

cat("\nGenerated figures:\n")

print(
  list.files(
    "figures",
    pattern = "^[0-9]{2}_.*\\.png$"
  )
)

cat("\nTime-series analysis completed successfully!\n")
