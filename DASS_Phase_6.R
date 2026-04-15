# ==============================================================================
# Phase 6: Multiple Linear Regression Analysis
# Standard: APA 7th Edition | Style: Minimalist/Grayscale
# ==============================================================================

# Load required libraries
# install.packages("broom") # Run once if not installed
library(readxl)
library(tidyverse)
library(gt)
library(broom)

# 1. Load and clean the dataset
# Ensure 'data.xlsx' is in your working directory
df <- read_excel("data.xlsx")
df_clean <- df %>% drop_na(DERS, AAQII, MAAS)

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
# SECTION A: Model Fitting and Extraction
# ==============================================================================

# Fit the standard model to get B, SE, t, p, and CIs
model <- lm(DERS ~ AAQII + MAAS, data = df_clean)

# Fit a standardized model (z-scores) to easily extract standardized betas (β)
model_std <- lm(scale(DERS) ~ scale(AAQII) + scale(MAAS), data = df_clean)

# Extract tidy coefficients (Unstandardized) with 95% Confidence Intervals
coef_data <- tidy(model, conf.int = TRUE)

# Extract Standardized Betas and add them to the main results
# Note: Intercept is NA for standardized coefficients
std_betas <- tidy(model_std)$estimate
coef_data <- coef_data %>%
  mutate(std_beta = std_betas) %>%
  select(term, estimate, std.error, std_beta, statistic, p.value, conf.low, conf.high)

# Clean up term names
coef_data <- coef_data %>%
  mutate(term = case_when(
    term == "(Intercept)" ~ "Constant",
    TRUE ~ term
  ))

# Extract general model fit statistics (R-squared, F, etc.)
model_fit <- glance(model)
fit_note <- sprintf(
  "Note. R² = %.3f, Adjusted R² = %.3f, F(%d, %d) = %.2f, p %s",
  model_fit$r.squared,
  model_fit$adj.r.squared,
  model_fit$df,
  model_fit$df.residual,
  model_fit$statistic,
  ifelse(model_fit$p.value < 0.001, "< .001", paste0("= ", round(model_fit$p.value, 3)))
)

# ==============================================================================
# SECTION B: APA 7 Regression Table
# ==============================================================================

# Create strictly formatted APA 7 table
regression_table <- coef_data %>%
  gt() %>%
  tab_header(
    title = "Table 6. Multiple Linear Regression Predicting DERS"
  ) %>%
  cols_label(
    term = "Predictor",
    estimate = "B",
    std.error = "SE",
    std_beta = "β",
    statistic = "t",
    p.value = "p",
    conf.low = "LL",
    conf.high = "UL"
  ) %>%
  tab_spanner(
    label = "95% CI for B",
    columns = c(conf.low, conf.high)
  ) %>%
  fmt_number(
    columns = c(estimate, std.error, std_beta, statistic, conf.low, conf.high), 
    decimals = 2
  ) %>%
  fmt_number(
    columns = p.value, 
    decimals = 3
  ) %>%
  text_transform(
    locations = cells_body(columns = p.value),
    fn = function(x) {
      ifelse(as.numeric(x) < 0.001, "< .001", x)
    }
  ) %>%
  sub_missing(
    columns = std_beta,
    missing_text = "-"
  ) %>%
  tab_source_note(
    source_note = fit_note
  ) %>%
  apply_apa_theme()

# Display Regression table
regression_table

# ==============================================================================
# SECTION C: Coefficient Forest Plot (Visualizing Effect Sizes)
# ==============================================================================

# Filter out the intercept for the plot, as its scale usually distorts the graph
plot_data <- coef_data %>% filter(term != "Constant")

# Generate Forest Plot (Grayscale & Minimalist)
coef_plot <- ggplot(plot_data, aes(x = estimate, y = reorder(term, estimate))) +
  # Add a vertical dashed line at 0 (No effect)
  geom_vline(xintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
  # Add error bars for 95% Confidence Intervals
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2, color = "#404040", linewidth = 1) +
  # Add points for the estimates (B)
  geom_point(size = 4, color = "black") +
  theme_classic() +
  labs(
    title = "Figure 8. Regression Coefficients with 95% CIs",
    subtitle = "Predicting Emotional Dysregulation (DERS)",
    x = "Unstandardized Estimate (B)",
    y = "Predictor Variable"
  ) +
  theme(
    plot.title = element_text(size = 12, face = "bold"),
    plot.subtitle = element_text(size = 10, color = "#404040", margin = margin(b = 15)),
    axis.title.y = element_blank(), # Remove Y axis title as variables are self-explanatory
    axis.text.y = element_text(size = 11, face = "bold", color = "black")
  )

# Display Coefficient Plot
print(coef_plot)