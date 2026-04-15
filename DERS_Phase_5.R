# ==============================================================================
# Phase 5: Gender Differences (Adaptive t-test with Assumption Checking)
# Standard: APA 7th Edition | Style: Minimalist/Grayscale
# ==============================================================================

# Load required libraries
library(readxl)
library(tidyverse)
library(gt)
library(car) # Required for Levene's Test

# Ensure 'data.xlsx' is in your working directory
df <- read_excel("data.xlsx")
df_clean <- df %>% drop_na(DERS, AAQII, MAAS, Gender)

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

# Define continuous variables for iteration
variables <- c("DERS", "AAQII", "MAAS")

# Execute adaptive t-tests based on Levene's test results
ttest_results <- map_dfr(variables, function(var) {
  
  formula_str <- paste(var, "~ Gender")
  
  # 1. Check Assumption: Levene's Test for Homogeneity of Variance
  levene_res <- leveneTest(as.formula(formula_str), data = df_clean, center = median)
  levene_p <- levene_res$`Pr(>F)`[1]
  
  # 2. Adaptive Logic: Determine which t-test to use
  # If p > .05, variances are equal (Student). If p <= .05, variances are unequal (Welch).
  variances_are_equal <- levene_p > 0.05
  test_used <- ifelse(variances_are_equal, "Student", "Welch")
  
  # 3. Run the appropriate t-test
  test <- t.test(as.formula(formula_str), data = df_clean, var.equal = variances_are_equal)
  
  # 4. Extract and store results
  tibble(
    Variable = var,
    Test_Type = test_used,
    Mean_Female = test$estimate[1],
    Mean_Male = test$estimate[2],
    t_statistic = test$statistic,
    df = test$parameter,
    p_value = test$p.value
  )
})

# Create APA 7 table for t-test results
ttest_table <- ttest_results %>%
  gt() %>%
  tab_header(
    title = "Table 5. Independent Samples t-test for Gender Differences",
    subtitle = "Note: Test type (Student or Welch) determined dynamically via Levene's Test."
  ) %>%
  cols_label(
    Variable = "Construct",
    Test_Type = "Test Used",
    Mean_Female = "Mean (Female)",
    Mean_Male = "Mean (Male)",
    t_statistic = "t",
    df = "df",
    p_value = "p"
  ) %>%
  fmt_number(columns = c(Mean_Female, Mean_Male, t_statistic, df), decimals = 2) %>%
  fmt_number(columns = c(p_value), decimals = 3) %>%
  text_transform(
    locations = cells_body(columns = p_value),
    fn = function(x) {
      ifelse(as.numeric(x) < 0.001, "< .001", x)
    }
  ) %>%
  apply_apa_theme()

# Display t-test table
ttest_table