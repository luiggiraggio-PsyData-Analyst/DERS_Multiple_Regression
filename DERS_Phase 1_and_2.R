# ==============================================================================
# Phase 1 & 2: Descriptive Statistics and Demographic Visualizations
# Standard: APA 7th Edition | Style: Minimalist/Grayscale
# ==============================================================================

# Load required libraries
library(readxl)
library(tidyverse)
library(gt)

# 1. Load the dataset
# Ensure 'data.xlsx' is in your working directory
df <- read_excel("data.xlsx")

# Helper function to apply a APA 7th Edition styling to gt tables.
# This approach avoids opt_table_lines() to prevent CSS conflicts in the viewer,
# forcing the horizontal borders to render correctly.
apply_apa_theme <- function(gt_object) {
  gt_object %>%
    tab_options(
      # Remove default outer borders
      table.border.top.style = "none",
      table.border.bottom.style = "none",
      # Remove internal grid lines
      table_body.hlines.style = "none",
      table_body.vlines.style = "none",
      # Force strict APA structural borders
      column_labels.border.top.color = "black",
      column_labels.border.top.width = px(2),
      column_labels.border.top.style = "solid",
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = px(1),
      column_labels.border.bottom.style = "solid",
      table_body.border.bottom.color = "black",
      table_body.border.bottom.width = px(2),
      table_body.border.bottom.style = "solid",
      # Formatting
      heading.align = "left",
      table.font.size = px(14),
      data_row.padding = px(5)
    )
}

# ==============================================================================
# SECTION A: Age Analysis (Descriptive Statistics & Histogram)
# ==============================================================================

# Calculate descriptive statistics for Age
age_stats <- df %>%
  summarise(
    N = n(),
    Mean = mean(Age, na.rm = TRUE),
    SD = sd(Age, na.rm = TRUE),
    Min = min(Age, na.rm = TRUE),
    Max = max(Age, na.rm = TRUE)
  ) %>%
  pivot_longer(everything(), names_to = "Statistic", values_to = "Value")

# Create formatted APA 7 table for Age
age_table <- age_stats %>%
  gt() %>%
  tab_header(title = "Table 1. Descriptive Statistics for Sample Age") %>%
  fmt_number(columns = Value, decimals = 2) %>%
  apply_apa_theme()

# Display Age table
age_table

# Generate Histogram for Age 
age_histogram <- ggplot(df, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "#808080", color = "black", alpha = 0.9) +
  theme_classic() +
  labs(
    title = "Figure 1. Distribution of Participants' Age",
    x = "Age (Years)",
    y = "Frequency"
  ) +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0),
    axis.title = element_text(size = 10)
  )

# Display Age histogram
print(age_histogram)

# ==============================================================================
# SECTION B: Gender Analysis (Frequency Table & Pie Chart)
# ==============================================================================

# Calculate frequencies and proportions for Gender
gender_data <- df %>%
  filter(!is.na(Gender)) %>%
  count(Gender) %>%
  mutate(Percentage = (n / sum(n)) * 100)

# Create formatted APA 7 table for Gender
gender_table <- gender_data %>%
  gt() %>%
  tab_header(title = "Table 2. Frequency Distribution by Gender") %>%
  cols_label(
    Gender = "Gender Category",
    n = "n",
    Percentage = "%"
  ) %>%
  fmt_number(columns = Percentage, decimals = 1) %>%
  apply_apa_theme()

# Display Gender table
gender_table

# Generate Pie Chart for Gender
# Positioning labels using cumulative sum for clean layout
gender_pie <- gender_data %>%
  arrange(desc(Gender)) %>%
  mutate(
    prop = n / sum(n),
    ypos = cumsum(prop) - 0.5 * prop
  ) %>%
  ggplot(aes(x = "", y = prop, fill = Gender)) +
  geom_bar(stat = "identity", width = 1, color = "black") +
  coord_polar("y", start = 0) +
  scale_fill_manual(values = c("Female" = "#D3D3D3", "Male" = "#696969")) +
  theme_void() +
  labs(title = "Figure 2. Gender Composition of the Sample") +
  geom_text(aes(y = ypos, label = paste0(round(Percentage, 1), "%")), 
            color = "black", size = 4, fontface = "bold") +
  theme(
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 10, face = "bold"),
    legend.position = "bottom"
  )

# Display Gender pie chart
print(gender_pie)