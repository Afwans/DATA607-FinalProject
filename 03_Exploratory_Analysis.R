
# ============================================================
# DATA 607 - Final Project
# Mortgage Interest Rates and U.S. Housing Prices
# Author: Mohd Afwan Shaikh
# Phase 3: Explore (OSEMN Framework)
# ============================================================

library(tidyverse)
library(lubridate)
library(scales)
library(patchwork)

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

# 2. Visualization theme ------------------------------------

theme_project <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17,
      color = "#17324D"
    ),
    plot.subtitle = element_text(
      size = 11,
      color = "#64748B"
    ),
    plot.caption = element_text(
      color = "#64748B",
      size = 9
    ),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    axis.title = element_text(face = "bold"),
    plot.title.position = "plot"
  )

theme_set(theme_project)

blue <- "#2563EB"
orange <- "#EA580C"
green <- "#059669"
purple <- "#7C3AED"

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
    )
  )

save_plot <- function(plot, filename,
                      width = 11, height = 6) {
  
  ggsave(
    filename = file.path("figures", filename),
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
}

# 3. Descriptive statistics ---------------------------------

selected_variables <- c(
  "home_value",
  "real_home_value",
  "mortgage_rate",
  "home_growth_mom",
  "home_growth_yoy",
  "mortgage_change_mom",
  "mortgage_change_yoy",
  "inflation_yoy",
  "unemployment_rate",
  "housing_starts"
)

descriptive_stats <- housing_data |>
  select(all_of(selected_variables)) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "value"
  ) |>
  group_by(variable) |>
  summarise(
    observations = sum(!is.na(value)),
    missing = sum(is.na(value)),
    mean = mean(value, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    minimum = min(value, na.rm = TRUE),
    maximum = max(value, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  descriptive_stats,
  "data/results/descriptive_statistics.csv"
)

# 4. Figure 1: Historical mortgage rates ---------------------

p1 <- ggplot(
  housing_data,
  aes(date, mortgage_rate)
) +
  geom_line(
    color = blue,
    linewidth = 0.9
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%")
  ) +
  scale_x_date(
    date_breaks = "4 years",
    date_labels = "%Y"
  ) +
  labs(
    title = "U.S. Mortgage Interest Rates",
    subtitle = "Monthly average 30-year fixed mortgage rates, 2000-2025",
    x = NULL,
    y = "Mortgage rate",
    caption = "Source: Freddie Mac via FRED"
  )

save_plot(p1, "01_mortgage_rate_trend.png")

# 5. Figure 2: Historical housing values ---------------------

p2 <- ggplot(
  housing_data,
  aes(date, home_value)
) +
  geom_area(
    fill = green,
    alpha = 0.12
  ) +
  geom_line(
    color = green,
    linewidth = 1
  ) +
  scale_y_continuous(
    labels = label_dollar()
  ) +
  scale_x_date(
    date_breaks = "4 years",
    date_labels = "%Y"
  ) +
  labs(
    title = "U.S. Typical Home Values",
    subtitle = "Zillow Home Value Index, 2000-2025",
    x = NULL,
    y = "Typical home value",
    caption = "Source: Zillow Research"
  )

save_plot(p2, "02_housing_value_trend.png")

# 6. Figure 3: Mortgage and housing trends -------------------

p3 <- (p1 / p2) +
  plot_annotation(
    title = "Mortgage Rates and the U.S. Housing Market",
    subtitle = "Comparing historical movements across 26 calendar years"
  )

save_plot(
  p3,
  "03_mortgage_housing_comparison.png",
  width = 12,
  height = 9
)

# 7. Figure 4: Nominal versus real housing values ------------

real_nominal_data <- housing_data |>
  select(
    date,
    home_value,
    real_home_value
  ) |>
  pivot_longer(
    cols = -date,
    names_to = "value_type",
    values_to = "value"
  ) |>
  mutate(
    value_type = recode(
      value_type,
      home_value = "Nominal home value",
      real_home_value = "Inflation-adjusted home value"
    )
  )

p4 <- ggplot(
  real_nominal_data,
  aes(date, value, color = value_type)
) +
  geom_line(linewidth = 1) +
  scale_color_manual(
    values = c(
      "Nominal home value" = blue,
      "Inflation-adjusted home value" = orange
    )
  ) +
  scale_y_continuous(
    labels = label_dollar()
  ) +
  scale_x_date(
    date_breaks = "4 years",
    date_labels = "%Y"
  ) +
  labs(
    title = "Nominal vs. Inflation-Adjusted Home Values",
    subtitle = "Real home values expressed in December 2025 dollars",
    x = NULL,
    y = "Home value",
    color = NULL,
    caption = "Sources: Zillow and FRED CPI"
  )

save_plot(p4, "04_nominal_vs_real_home_values.png")

# 8. Figure 5: Annual home value growth -----------------------

p5 <- housing_data |>
  filter(!is.na(home_growth_yoy)) |>
  ggplot(
    aes(date, home_growth_yoy)
  ) +
  geom_col(
    aes(fill = home_growth_yoy >= 0),
    width = 25
  ) +
  geom_hline(
    yintercept = 0,
    color = "gray40"
  ) +
  scale_fill_manual(
    values = c(
      "TRUE" = green,
      "FALSE" = "#DC2626"
    ),
    guide = "none"
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%")
  ) +
  scale_x_date(
    date_breaks = "4 years",
    date_labels = "%Y"
  ) +
  labs(
    title = "Annual U.S. Home Value Growth",
    subtitle = "Year-over-year percentage change",
    x = NULL,
    y = "Annual growth",
    caption = "Source: Zillow Research"
  )

save_plot(p5, "05_annual_housing_growth.png")

# 9. Figure 6: Mortgage changes versus housing growth --------

scatter_data <- housing_data |>
  drop_na(
    mortgage_change_yoy,
    home_growth_yoy
  )

pearson_r <- cor(
  scatter_data$mortgage_change_yoy,
  scatter_data$home_growth_yoy
)

p6 <- ggplot(
  scatter_data,
  aes(
    mortgage_change_yoy,
    home_growth_yoy
  )
) +
  geom_point(
    color = blue,
    alpha = 0.55,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = orange,
    se = FALSE,
    linewidth = 1.1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray60"
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "gray60"
  ) +
  labs(
    title = "Mortgage Rate Changes vs. Home Value Growth",
    subtitle = paste0(
      "Descriptive Pearson correlation: ",
      round(pearson_r, 3)
    ),
    x = "Annual mortgage rate change (percentage points)",
    y = "Annual home value growth (%)",
    caption = "Association does not establish causation."
  )

save_plot(p6, "06_mortgage_housing_scatter.png")



# 10. Figure 7: Correlation heatmap --------------------------

correlation_variables <- housing_data |>
  select(
    home_growth_yoy,
    mortgage_change_yoy,
    inflation_yoy,
    unemployment_rate,
    housing_starts_growth_yoy
  )

correlation_matrix <- cor(
  correlation_variables,
  use = "complete.obs",
  method = "pearson"
)

correlation_long <- as.data.frame(
  as.table(correlation_matrix)
) |>
  as_tibble() |>
  rename(
    variable_1 = Var1,
    variable_2 = Var2,
    correlation = Freq
  )

write_csv(
  correlation_long,
  "data/results/correlation_matrix.csv"
)

# Display labels

pretty_labels <- c(
  "Home growth",
  "Mortgage change",
  "Inflation",
  "Unemployment",
  "Housing starts growth"
)

# Create heatmap using Base R graphics

png(
  filename = "figures/07_correlation_heatmap.png",
  width = 3000,
  height = 2400,
  res = 300,
  bg = "white"
)

par(
  mar = c(10, 10, 5, 3),
  family = "sans"
)

n <- ncol(correlation_matrix)

heatmap_colors <- colorRampPalette(
  c("#DC2626", "#FFFFFF", "#2563EB")
)(201)

plot(
  NA,
  xlim = c(0.5, n + 0.5),
  ylim = c(0.5, n + 0.5),
  axes = FALSE,
  xlab = "",
  ylab = "",
  asp = 1,
  main = "Economic Variable Correlations",
  cex.main = 1.5
)

for (i in seq_len(n)) {
  
  for (j in seq_len(n)) {
    
    value <- correlation_matrix[i, j]
    
    color_index <- round(
      (value + 1) * 100
    ) + 1
    
    y_position <- n - i + 1
    
    rect(
      j - 0.5,
      y_position - 0.5,
      j + 0.5,
      y_position + 0.5,
      col = heatmap_colors[color_index],
      border = "white",
      lwd = 2
    )
    
    text(
      j,
      y_position,
      labels = sprintf("%.2f", value),
      col = ifelse(
        abs(value) > 0.65,
        "white",
        "#172033"
      ),
      cex = 1.3,
      font = 2
    )
  }
}

axis(
  1,
  at = seq_len(n),
  labels = pretty_labels,
  las = 2,
  tick = FALSE,
  cex.axis = 0.9
)

axis(
  2,
  at = seq_len(n),
  labels = rev(pretty_labels),
  las = 2,
  tick = FALSE,
  cex.axis = 0.9
)

mtext(
  "Pearson correlation: red = negative, blue = positive",
  side = 3,
  line = 0.5,
  cex = 0.9
)

dev.off()

cat("\nCorrelation heatmap saved successfully!\n")

# 11. Economic period summary -------------------------------

period_summary <- housing_data |>
  group_by(economic_period) |>
  summarise(
    observations = n(),
    average_mortgage_rate =
      mean(mortgage_rate, na.rm = TRUE),
    average_home_value =
      mean(home_value, na.rm = TRUE),
    average_annual_home_growth =
      mean(home_growth_yoy, na.rm = TRUE),
    average_inflation =
      mean(inflation_yoy, na.rm = TRUE),
    average_unemployment =
      mean(unemployment_rate, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  period_summary,
  "data/results/economic_period_summary.csv"
)

# 12. Figure 8: Growth across economic periods ---------------

p8 <- housing_data |>
  filter(!is.na(home_growth_yoy)) |>
  ggplot(
    aes(
      economic_period,
      home_growth_yoy,
      fill = economic_period
    )
  ) +
  geom_boxplot(
    alpha = 0.75,
    outlier.alpha = 0.4
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray40"
  ) +
  scale_fill_manual(
    values = c(
      blue,
      "#DC2626",
      green,
      purple,
      orange
    )
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%")
  ) +
  coord_flip() +
  labs(
    title = "Housing Growth Across Economic Periods",
    subtitle = "Distribution of year-over-year home value growth",
    x = NULL,
    y = "Annual home value growth"
  ) +
  theme(legend.position = "none")

save_plot(
  p8,
  "08_growth_by_economic_period.png"
)

# 13. Calculate preliminary findings ------------------------

first_row <- slice_head(housing_data, n = 1)
last_row <- slice_tail(housing_data, n = 1)

preliminary_findings <- tibble(
  metric = c(
    "Starting home value",
    "Ending home value",
    "Nominal home value growth (%)",
    "Real home value growth (%)",
    "Average mortgage rate (%)",
    "Minimum mortgage rate (%)",
    "Maximum mortgage rate (%)",
    "Pearson correlation: annual rate change vs growth",
    "Spearman correlation: annual rate change vs growth"
  ),
  value = c(
    first_row$home_value,
    last_row$home_value,
    (
      last_row$home_value /
        first_row$home_value - 1
    ) * 100,
    (
      last_row$real_home_value /
        first_row$real_home_value - 1
    ) * 100,
    mean(housing_data$mortgage_rate),
    min(housing_data$mortgage_rate),
    max(housing_data$mortgage_rate),
    pearson_r,
    cor(
      scatter_data$mortgage_change_yoy,
      scatter_data$home_growth_yoy,
      method = "spearman"
    )
  )
)

write_csv(
  preliminary_findings,
  "data/results/preliminary_findings.csv"
)

# 14. Display results ---------------------------------------

cat("\n========================================\n")
cat("EXPLORATORY DATA ANALYSIS SUMMARY\n")
cat("========================================\n")

cat("\nDescriptive statistics:\n")
print(descriptive_stats, n = Inf, width = Inf)

cat("\nEconomic period summary:\n")
print(period_summary, n = Inf, width = Inf)

cat("\nCorrelation matrix:\n")
print(round(correlation_matrix, 3))

cat("\nPreliminary findings:\n")
print(preliminary_findings, n = Inf, width = Inf)

cat("\nGenerated figures:\n")
print(
  list.files(
    "figures",
    pattern = "^[0-9]{2}_.*\\.png$"
  )
)

cat("\nExploratory data analysis completed successfully!\n")
