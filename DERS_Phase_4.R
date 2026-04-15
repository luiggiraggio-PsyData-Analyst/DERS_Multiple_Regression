# ==============================================================================
# Phase 4: Bivariate Analysis (Correlations and Scatter Plots)
# Standard: APA 7th Edition | Style: Minimalist/Grayscale
# ==============================================================================

# Load required libraries
library(readxl)
library(tidyverse)
library(gt)

# 1. Load and clean the dataset
# Ensure 'data.xlsx' is in your working directory
df <- read_excel("data.xlsx")

# Ensure clean data for continuous variables to prevent correlation errors
df_clean <- df %>% drop_na(DERS, AAQII, MAAS)

# Helper function to apply APA 7th Edition styling to gt tables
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
# SECTION A: Pearson Correlation Matrix
# ==============================================================================

# Calculate Pearson correlations and extract test statistics
cor_ders_aaqii <- cor.test(df_clean$DERS, df_clean$AAQII)
cor_ders_maas  <- cor.test(df_clean$DERS, df_clean$MAAS)
cor_aaqii_maas <- cor.test(df_clean$AAQII, df_clean$MAAS)

# Build a tidy dataframe for the correlation results
cor_results <- tibble(
  Pair = c("DERS & AAQII", "DERS & MAAS", "AAQII & MAAS"),
  r = c(cor_ders_aaqii$estimate, cor_ders_maas$estimate, cor_aaqii_maas$estimate),
  df = c(cor_ders_aaqii$parameter, cor_ders_maas$parameter, cor_aaqii_maas$parameter),
  p_value = c(cor_ders_aaqii$p.value, cor_ders_maas$p.value, cor_aaqii_maas$p.value)
)

# Create APA 7 table for Correlations
cor_table <- cor_results %>%
  gt() %>%
  tab_header(
    title = "Table 4. Pearson Correlations Between Psychological Constructs"
  ) %>%
  cols_label(
    Pair = "Variable Pair",
    r = "Pearson's r",
    df = "df",
    p_value = "p"
  ) %>%
  fmt_number(
    columns = c(r), 
    decimals = 3
  ) %>%
  fmt_number(
    columns = c(p_value), 
    decimals = 3
  ) %>%
  # Apply APA formatting for p-values lower than .001
  text_transform(
    locations = cells_body(columns = p_value),
    fn = function(x) {
      ifelse(as.numeric(x) < 0.001, "< .001", x)
    }
  ) %>%
  apply_apa_theme()

# Display Correlation table
cor_table

# ==============================================================================
# SECTION B: Scatter Plots with Linear Fit
# ==============================================================================

# 1. DERS vs AAQII
plot_ders_aaqii <- ggplot(df_clean, aes(x = AAQII, y = DERS)) +
  geom_point(color = "#404040", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "black", se = TRUE, fill = "#D3D3D3") +
  theme_classic() +
  labs(
    title = "Figure 5. Association Between AAQII and DERS",
    x = "Psychological Inflexibility (AAQII)", 
    y = "Emotional Dysregulation (DERS)"
  ) +
  theme(plot.title = element_text(size = 12, face = "bold"))

print(plot_ders_aaqii)

# 2. DERS vs MAAS
plot_ders_maas <- ggplot(df_clean, aes(x = MAAS, y = DERS)) +
  geom_point(color = "#404040", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "black", se = TRUE, fill = "#D3D3D3") +
  theme_classic() +
  labs(
    title = "Figure 6. Association Between MAAS and DERS",
    x = "Mindfulness (MAAS)", 
    y = "Emotional Dysregulation (DERS)"
  ) +
  theme(plot.title = element_text(size = 12, face = "bold"))

print(plot_ders_maas)

# 3. AAQII vs MAAS
plot_aaqii_maas <- ggplot(df_clean, aes(x = MAAS, y = AAQII)) +
  geom_point(color = "#404040", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "black", se = TRUE, fill = "#D3D3D3") +
  theme_classic() +
  labs(
    title = "Figure 7. Association Between MAAS and AAQII",
    x = "Mindfulness (MAAS)", 
    y = "Psychological Inflexibility (AAQII)"
  ) +
  theme(plot.title = element_text(size = 12, face = "bold"))

print(plot_aaqii_maas)