# ==============================================================================
# Phase 3: Continuous Variables Descriptives and Regression Assumptions
# Standard: APA 7th Edition | Style: Minimalist/Grayscale
# ==============================================================================

# Load required libraries
# install.packages(c("moments", "lmtest", "car")) # Run once if not installed
library(readxl)
library(tidyverse)
library(gt)
library(moments) # For Skewness and Kurtosis
library(lmtest)  # For Breusch-Pagan test
library(car)     # For VIF (Variance Inflation Factor)

# 1. Load the dataset
# Ensure 'data.xlsx' is in your working directory
df <- read_excel("data.xlsx")

# Helper function for APA 7th Edition styling
apply_apa_theme <- function(gt_object) {
  gt_object %>%
    tab_options(
      table.border.top.style = "none",
      table.border.bottom.style = "none",
      table_body.hlines.style = "none",
      table_body.vlines.style = "none",
      column_labels.border.top.color = "black",
      column_labels.border.top.width = px(2),
      column_labels.border.top.style = "solid",
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = px(1),
      column_labels.border.bottom.style = "solid",
      table_body.border.bottom.color = "black",
      table_body.border.bottom.width = px(2),
      table_body.border.bottom.style = "solid",
      heading.align = "left",
      table.font.size = px(14),
      data_row.padding = px(5)
    )
}

# ==============================================================================
# SECTION A: Descriptive Statistics for Continuous Psychometric Variables
# ==============================================================================

# Calculate descriptive statistics including Skewness and Kurtosis
psychometric_stats <- df %>%
  select(DERS, AAQII, MAAS) %>%
  drop_na() %>%
  summarise(across(everything(), list(
    Mean = mean,
    SD = sd,
    Min = min,
    Max = max,
    Skewness = skewness,
    Kurtosis = kurtosis
  ))) %>%
  pivot_longer(everything(), names_to = c("Variable", "Statistic"), names_sep = "_") %>%
  pivot_wider(names_from = Statistic, values_from = value)

# Create formatted APA 7 table
psych_table <- psychometric_stats %>%
  gt() %>%
  tab_header(title = "Table 3. Descriptive Statistics for DERS, AAQII, and MAAS") %>%
  fmt_number(
    columns = c(Mean, SD, Skewness, Kurtosis), 
    decimals = 2
  ) %>%
  cols_label(
    Variable = "Construct"
  ) %>%
  apply_apa_theme()

# Display the descriptive table
psych_table

# ==============================================================================
# SECTION B: Multiple Linear Regression Assumption Checks
# Model: DERS (Dependent) ~ AAQII + MAAS (Independents)
# ==============================================================================

# Fit the baseline regression model to extract residuals and metrics
model <- lm(DERS ~ AAQII + MAAS, data = df)

# 1. Normality of Residuals (Shapiro-Wilk Test)
shapiro_test <- shapiro.test(resid(model))
normality_met <- shapiro_test$p.value > 0.05

# 2. Homoscedasticity (Breusch-Pagan Test)
bp_test <- bptest(model)
homoscedasticity_met <- bp_test$p.value > 0.05

# 3. Multicollinearity (Variance Inflation Factor)
vif_values <- vif(model)
multicollinearity_met <- all(vif_values < 5) # VIF < 5 is a standard conservative threshold

# Quality Control Logic
cat("\n--- Regression Assumption Check Results ---\n")
cat(sprintf("Normality of Residuals (p > 0.05): %s (p = %.3f)\n", normality_met, shapiro_test$p.value))
cat(sprintf("Homoscedasticity (p > 0.05): %s (p = %.3f)\n", homoscedasticity_met, bp_test$p.value))
cat(sprintf("Multicollinearity (VIF < 5): %s (Max VIF = %.2f)\n", multicollinearity_met, max(vif_values)))
cat("-------------------------------------------\n")

if (normality_met && homoscedasticity_met && multicollinearity_met) {
  cat("\nQUALITY CONTROL PASSED: Go for regression.\n")
} else {
  cat("\nQUALITY CONTROL FAILED: One or more regression assumptions are not met.\n")
  cat("Recommendation: Consider robust regression, transformation of variables, or non-parametric alternatives.\n")
}

# ==============================================================================
# SECTION C: Diagnostic Visualizations for Assumptions
# ==============================================================================

# Prepare a data frame containing residuals and fitted values for ggplot
diag_data <- tibble(
  Fitted = fitted(model),
  Residuals = resid(model),
  Std_Residuals = rstandard(model)
)

# 1. QQ Plot for Normality of Residuals
qq_plot <- ggplot(diag_data, aes(sample = Std_Residuals)) +
  stat_qq(color = "#404040", alpha = 0.7) +
  stat_qq_line(color = "black", linetype = "dashed") +
  theme_classic() +
  labs(
    title = "Figure 3. Q-Q Plot of Standardized Residuals",
    x = "Theoretical Quantiles",
    y = "Standardized Residuals"
  ) +
  theme(plot.title = element_text(size = 12, face = "bold"))

print(qq_plot)

# 2. Residuals vs Fitted for Homoscedasticity and Linearity
resid_plot <- ggplot(diag_data, aes(x = Fitted, y = Residuals)) +
  geom_point(color = "#404040", alpha = 0.7) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE, color = "black") +
  theme_classic() +
  labs(
    title = "Figure 4. Residuals vs Fitted Values",
    x = "Fitted Values (Predicted DERS)",
    y = "Residuals"
  ) +
  theme(plot.title = element_text(size = 12, face = "bold"))

print(resid_plot)