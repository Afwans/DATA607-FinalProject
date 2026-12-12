
# ============================================================
# DATA 607 - Final Project
# Mortgage Interest Rates and U.S. Housing Prices
# Author: Mohd Afwan Shaikh
# Phase 4: Model (OSEMN Framework)
# ============================================================

library(tidyverse)
library(lubridate)
library(broom)
library(lmtest)
library(sandwich)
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

# 2. Prepare analytical dataset -----------------------------

period_order <- c(
  "Pre-Housing Crisis",
  "Housing Crisis",
  "Post-Crisis Recovery",
  "Pandemic Period",
  "Post-Pandemic Period"
)

housing_data <- housing_data |>
  mutate(
    economic_period = factor(
      economic_period,
      levels = period_order
    ),
    
    home_growth_lag_1 = lag(home_growth_mom),
    
    inflation_mom = (
      cpi / lag(cpi) - 1
    ) * 100,
    
    unemployment_change_mom =
      unemployment_rate - lag(unemployment_rate),
    
    housing_starts_growth_mom = (
      housing_starts / lag(housing_starts) - 1
    ) * 100,
    
    # Identify variables affected by interpolation
    imputation_affected_yoy =
      cpi_imputed |
      unemployment_imputed |
      lag(cpi_imputed, 12, default = FALSE),
    
    imputation_affected_mom =
      cpi_imputed |
      unemployment_imputed |
      lag(cpi_imputed, 1, default = FALSE) |
      lag(unemployment_imputed, 1, default = FALSE)
  )

annual_data <- housing_data |>
  drop_na(
    home_growth_yoy,
    mortgage_change_yoy,
    inflation_yoy,
    unemployment_rate,
    housing_starts_growth_yoy,
    economic_period
  )

monthly_data <- housing_data |>
  drop_na(
    home_growth_mom,
    mortgage_change_mom,
    home_growth_lag_1,
    inflation_mom,
    unemployment_change_mom,
    housing_starts_growth_mom
  )

cat("\nAnnual growth model observations:",
    nrow(annual_data), "\n")

cat("Monthly growth model observations:",
    nrow(monthly_data), "\n")

# 3. Hypothesis testing -------------------------------------

# H0: Mortgage rate change coefficient = 0
# H1: Mortgage rate change coefficient != 0

# 4. Build regression models --------------------------------

model_1 <- lm(
  home_growth_yoy ~ mortgage_change_yoy,
  data = annual_data
)

model_2 <- lm(
  home_growth_yoy ~
    mortgage_change_yoy +
    inflation_yoy,
  data = annual_data
)

model_3 <- lm(
  home_growth_yoy ~
    mortgage_change_yoy +
    inflation_yoy +
    unemployment_rate +
    housing_starts_growth_yoy,
  data = annual_data
)

model_4 <- lm(
  home_growth_yoy ~
    mortgage_change_yoy +
    inflation_yoy +
    unemployment_rate +
    housing_starts_growth_yoy +
    economic_period,
  data = annual_data
)

model_5 <- lm(
  home_growth_mom ~
    mortgage_change_mom +
    home_growth_lag_1 +
    inflation_mom +
    unemployment_change_mom +
    housing_starts_growth_mom,
  data = monthly_data
)

models <- list(
  Model_1 = model_1,
  Model_2 = model_2,
  Model_3 = model_3,
  Model_4 = model_4,
  Model_5 = model_5
)

# 5. Newey-West robust standard errors ----------------------

# Annual growth observations overlap across months.
# HAC standard errors account for serial correlation
# and heteroskedasticity.

robust_results <- function(model, model_name,
                           lag_length = 12) {
  
  covariance <- NeweyWest(
    model,
    lag = lag_length,
    prewhite = FALSE,
    adjust = TRUE
  )
  
  robust_test <- coeftest(
    model,
    vcov. = covariance
  )
  
  result <- as.data.frame(
    unclass(robust_test)
  )
  
  names(result) <- c(
    "estimate",
    "std_error",
    "statistic",
    "p_value"
  )
  
  critical_value <- qt(
    0.975,
    df = df.residual(model)
  )
  
  result |>
    rownames_to_column("term") |>
    as_tibble() |>
    mutate(
      model = model_name,
      conf_low =
        estimate - critical_value * std_error,
      conf_high =
        estimate + critical_value * std_error,
      significant = p_value < 0.05,
      hac_lag = lag_length
    ) |>
    select(
      model,
      term,
      estimate,
      std_error,
      statistic,
      p_value,
      conf_low,
      conf_high,
      significant,
      hac_lag
    )
}

regression_results <- imap_dfr(
  models,
  function(model, model_name) {
    
    robust_results(
      model,
      model_name,
      lag_length = ifelse(
        model_name == "Model_5",
        6,
        12
      )
    )
  }
)

write_csv(
  regression_results,
  "data/results/regression_coefficients.csv"
)


# 6. Model performance summary ------------------------------

model_comparison <- imap_dfr(
  models,
  function(fitted_model, model_name) {
    
    # Calculate RMSE before creating the summary table
    model_rmse <- sqrt(
      mean(residuals(fitted_model)^2)
    )
    
    broom::glance(fitted_model) |>
      transmute(
        model = model_name,
        observations = nobs,
        r_squared = r.squared,
        adjusted_r_squared = adj.r.squared,
        residual_sd = sigma,
        aic = AIC,
        bic = BIC,
        rmse = model_rmse
      )
  }
)

write_csv(
  model_comparison,
  "data/results/model_comparison.csv"
)

cat("\nModel performance summary saved successfully!\n")

print(model_comparison, width = Inf)


# 7. Extract mortgage rate coefficients ---------------------

mortgage_effects <- regression_results |>
  filter(
    term %in% c(
      "mortgage_change_yoy",
      "mortgage_change_mom"
    )
  )

write_csv(
  mortgage_effects,
  "data/results/mortgage_rate_effects.csv"
)

# 8. Multicollinearity assessment ---------------------------

# Calculate VIF manually without additional packages.

calculate_vif <- function(model) {
  
  x <- model.matrix(model)
  
  x <- x[
    ,
    colnames(x) != "(Intercept)",
    drop = FALSE
  ]
  
  map_dfr(
    seq_len(ncol(x)),
    function(i) {
      
      dependent <- x[, i]
      
      independent <- x[
        ,
        -i,
        drop = FALSE
      ]
      
      auxiliary_model <- lm(
        dependent ~ independent
      )
      
      r_squared <- summary(
        auxiliary_model
      )$r.squared
      
      tibble(
        variable = colnames(x)[i],
        vif = 1 / (1 - r_squared)
      )
    }
  )
}

vif_results <- calculate_vif(model_3)

write_csv(
  vif_results,
  "data/results/multicollinearity_vif.csv"
)

# 9. Regression diagnostic tests ----------------------------

diagnostic_results <- imap_dfr(
  models,
  function(model, model_name) {
    
    bp <- bptest(model)
    
    bg <- bgtest(
      model,
      order = 12
    )
    
    tibble(
      model = model_name,
      breusch_pagan_statistic =
        unname(bp$statistic),
      breusch_pagan_p_value =
        bp$p.value,
      breusch_godfrey_statistic =
        unname(bg$statistic),
      breusch_godfrey_p_value =
        bg$p.value
    )
  }
)

write_csv(
  diagnostic_results,
  "data/results/regression_diagnostics.csv"
)

# 10. Sensitivity to HAC lag selection ----------------------

hac_sensitivity <- map_dfr(
  c(6, 12, 18, 24),
  function(lag_length) {
    
    robust_results(
      model_3,
      "Model_3",
      lag_length = lag_length
    ) |>
      filter(term == "mortgage_change_yoy")
  }
)

write_csv(
  hac_sensitivity,
  "data/results/hac_sensitivity.csv"
)

# 11. Sensitivity to interpolated observations --------------

sensitivity_data <- annual_data |>
  filter(!imputation_affected_yoy)

sensitivity_model <- lm(
  formula(model_3),
  data = sensitivity_data
)

# The excluded October 2025 row is near the end.
# Insert zero score contributions for excluded dates
# so HAC covariance preserves monthly spacing.

sensitivity_scores <- matrix(
  0,
  nrow = nrow(annual_data),
  ncol = length(coef(sensitivity_model))
)

retained <- !annual_data$imputation_affected_yoy

sensitivity_scores[retained, ] <-
  estfun(sensitivity_model)

n_retained <- nrow(sensitivity_data)
n_total <- nrow(annual_data)
k <- ncol(sensitivity_scores)

meat <- crossprod(sensitivity_scores)

for (h in 1:12) {
  
  weight <- 1 - h / 13
  
  cross_term <- crossprod(
    sensitivity_scores[
      (h + 1):n_total, , drop = FALSE
    ],
    sensitivity_scores[
      1:(n_total - h), , drop = FALSE
    ]
  )
  
  meat <- meat +
    weight * (cross_term + t(cross_term))
}

x <- model.matrix(sensitivity_model)
bread_inverse <- solve(crossprod(x))

sensitivity_cov <- bread_inverse %*%
  meat %*%
  bread_inverse *
  n_retained / (n_retained - k)

sensitivity_test <- coeftest(
  sensitivity_model,
  vcov. = sensitivity_cov
)

sensitivity_row <- sensitivity_test[
  "mortgage_change_yoy", 
]

sensitivity_results <- bind_rows(
  
  robust_results(
    model_3,
    "Full sample",
    lag_length = 12
  ) |>
    filter(term == "mortgage_change_yoy") |>
    transmute(
      model,
      estimate,
      std_error,
      p_value,
      observations = nobs(model_3)
    ),
  
  tibble(
    model = "Exclude imputed observations",
    estimate = unname(sensitivity_row[1]),
    std_error = unname(sensitivity_row[2]),
    p_value = unname(sensitivity_row[4]),
    observations = n_retained
  )
)

write_csv(
  sensitivity_results,
  "data/results/imputation_sensitivity.csv"
)

# 12. Figure 9: Mortgage coefficient comparison -------------

annual_effects <- mortgage_effects |>
  filter(model != "Model_5") |>
  mutate(
    model = factor(
      model,
      levels = rev(
        c(
          "Model_1",
          "Model_2",
          "Model_3",
          "Model_4"
        )
      )
    )
  )

p9 <- ggplot(
  annual_effects,
  aes(x = estimate, y = model)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "gray40"
  ) +
  geom_segment(
    aes(
      x = conf_low,
      xend = conf_high,
      yend = model
    ),
    linewidth = 1,
    color = "#64748B"
  ) +
  geom_point(
    size = 4,
    color = "#2563EB"
  ) +
  labs(
    title = "Mortgage Rate Coefficients Across Models",
    subtitle = "Estimates with 95% Newey-West confidence intervals",
    x = "Annual home growth change per 1 pp mortgage rate change",
    y = NULL,
    caption = "Regression associations, not causal effects."
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "figures/09_regression_coefficients.png",
  p9,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 13. Figure 10: Actual versus fitted growth -----------------

fitted_data <- annual_data |>
  mutate(
    fitted_growth = fitted(model_3)
  ) |>
  select(
    date,
    home_growth_yoy,
    fitted_growth
  ) |>
  pivot_longer(
    cols = -date,
    names_to = "series",
    values_to = "growth"
  ) |>
  mutate(
    series = recode(
      series,
      home_growth_yoy = "Actual",
      fitted_growth = "Fitted"
    )
  )

p10 <- ggplot(
  fitted_data,
  aes(date, growth, color = series)
) +
  geom_line(linewidth = 0.9) +
  scale_color_manual(
    values = c(
      "Actual" = "#2563EB",
      "Fitted" = "#EA580C"
    )
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%")
  ) +
  labs(
    title = "Actual vs. Fitted Annual Home Value Growth",
    subtitle = "Multivariable regression (Model 3)",
    x = NULL,
    y = "Annual home value growth",
    color = NULL,
    caption = "In-sample fitted values, not forecasts."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(
  "figures/10_actual_vs_fitted_growth.png",
  p10,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 14. Figure 11: Regression residual diagnostics ------------

png(
  "figures/11_regression_diagnostics.png",
  width = 3300,
  height = 2400,
  res = 300,
  bg = "white"
)

par(mfrow = c(2, 2))

plot(
  model_3,
  which = c(1, 2, 3, 5)
)

dev.off()

# 15. Figure 12: Residual autocorrelation --------------------

png(
  "figures/12_residual_autocorrelation.png",
  width = 3300,
  height = 1800,
  res = 300,
  bg = "white"
)

acf(
  residuals(model_3),
  lag.max = 36,
  main = "Residual Autocorrelation: Model 3"
)

dev.off()

# 16. Display results ---------------------------------------

cat("\n========================================\n")
cat("STATISTICAL ANALYSIS SUMMARY\n")
cat("========================================\n")

cat("\nModel comparison:\n")
print(model_comparison, width = Inf)

cat("\nMortgage rate coefficients:\n")
print(mortgage_effects, width = Inf)

cat("\nFull regression coefficients:\n")
print(regression_results, n = Inf, width = Inf)

cat("\nMulticollinearity assessment:\n")
print(vif_results, width = Inf)

cat("\nRegression diagnostic tests:\n")
print(diagnostic_results, width = Inf)

cat("\nHAC sensitivity analysis:\n")
print(hac_sensitivity, width = Inf)

cat("\nImputation sensitivity analysis:\n")
print(sensitivity_results, width = Inf)

cat("\nGenerated figures:\n")

print(
  list.files(
    "figures",
    pattern = "^[0-9]{2}_.*\\.png$"
  )
)

cat("\nStatistical analysis completed successfully!\n")
