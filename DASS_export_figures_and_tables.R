# ==============================================================================
# Global Export Module (Phases 1-6)
# Standard: APA 7th Edition | Resolution: 300 DPI
# ==============================================================================

# 1. Create directory structure for a clean GitHub repository
if (!dir.exists("outputs")) dir.create("outputs")
if (!dir.exists("outputs/tables")) dir.create("outputs/tables")
if (!dir.exists("outputs/figures")) dir.create("outputs/figures")

# ==============================================================================
# SECTION A: Exporting Tables (gt objects)
# ==============================================================================

# Phase 1: Demographics
gtsave(age_table,      "outputs/tables/Table1_Age_Descriptives.png")
gtsave(gender_table,   "outputs/tables/Table2_Gender_Frequencies.png")

# Phase 3: Psychometrics & Descriptive Statistics
gtsave(psych_table,    "outputs/tables/Table3_Psychometric_Descriptives.png")

# Phase 4: Bivariate Correlations
gtsave(cor_table,      "outputs/tables/Table4_Correlation_Matrix.png")

# Phase 5: Gender Differences (t-tests)
gtsave(ttest_table,    "outputs/tables/Table5_Gender_t_tests.png")

# Phase 6: Multiple Linear Regression Results
gtsave(regression_table, "outputs/tables/Table6_Regression_Results.png")

# ==============================================================================
# SECTION B: Exporting Figures (ggplot2 objects)
# ==============================================================================

# Helper function to maintain consistent APA sizing and high resolution
save_apa_plot <- function(plot_obj, filename) {
  ggsave(
    filename = paste0("outputs/figures/", filename),
    plot = plot_obj,
    device = "png",
    width = 7,      # Standard academic width in inches
    height = 5,     # Balanced aspect ratio
    units = "in",
    dpi = 300       # High definition for portfolio presentation
  )
}

# Phase 1: Distributions
save_apa_plot(age_histogram, "Figure1_Age_Histogram.png")
save_apa_plot(gender_pie,    "Figure2_Gender_PieChart.png")

# Phase 3: Regression Diagnostics
save_apa_plot(qq_plot,       "Figure3_QQ_Plot.png")
save_apa_plot(resid_plot,    "Figure4_Residuals_Fitted.png")

# Phase 4: Correlation Scatter Plots
save_apa_plot(plot_ders_aaqii, "Figure5_Scatter_DERS_AAQII.png")
save_apa_plot(plot_ders_maas,  "Figure6_Scatter_DERS_MAAS.png")
save_apa_plot(plot_aaqii_maas, "Figure7_Scatter_AAQII_MAAS.png")

# Phase 6: Regression Forest Plot (Effect Sizes)
save_apa_plot(coef_plot,       "Figure8_Regression_Coefficients.png")

cat("\n[SUCCESS] All tables and figures exported to the 'outputs/' folder.\n")