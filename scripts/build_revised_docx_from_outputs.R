if (!requireNamespace("officer", quietly = TRUE)) {
  install.packages("officer", repos = "https://cloud.r-project.org")
}
library(officer)

dir.create("outputs", recursive = TRUE, showWarnings = FALSE)
out_docx <- "outputs/Manuscript_20261206_3_REV.docx"

doc <- read_docx()

doc <- body_add_par(doc, "Quantile Regression of Global Health Efficiency Trajectories: A Statistical Machine-Learning Approach", style = "heading 1")
doc <- body_add_par(doc, "Romuald Guédé", style = "Normal")

doc <- body_add_par(doc, "Abstract", style = "heading 2")
doc <- body_add_par(doc, "Background: Global health systems display substantial structural heterogeneity and non-linear performance patterns that are not well captured by traditional mean-based econometric approaches. This study examines the evolution of global health system efficiency from 2000 to 2025, with particular attention to the structural shift following the 2020 global shock.", style = "Normal")
doc <- body_add_par(doc, "Methods: We develop a multi-stage analytical framework that integrates frontier econometrics with statistical machine learning. A Likelihood Ratio test strongly supports a flexible translog production frontier (Stat=378.92, p<0.001). Efficiency scores are estimated using bias-corrected Data Envelopment Analysis (DEA) with the Simar-Wilson (2007) double-bootstrap procedure, followed by the identification of performance trajectories. Quantile Regression Forests (QRF) are then applied to model non-linear predictors across the efficiency distribution, while cross-method rank comparison between bias-corrected DEA and SFA scores indicates statistically significant negative rank correlation reflecting opposite frontier orientations (rho=-0.718, p<0.001).", style = "Normal")
doc <- body_add_par(doc, "Results: Rather than indicating a universal collapse of cross-country disparities across all specifications, efficiency trajectories display substantial heterogeneity over 2000-2025, with sensitivity checks across returns to scale assumptions, model orientations, and outlier treatments showing that terminal year scores are conditional on specification choices and 2025 data availability. QRF models outperform linear quantile regression (R2=0.976 vs 0.880; MAE=0.006 vs 0.018; RMSE=0.011 vs 0.026), and determinants vary substantially across quantiles: institutional quality and infrastructure underpin performance in lower-efficiency systems (Q10), while education expenditure (Importance=0.63) and economic/innovation capacity are key drivers among upper-quantile systems (Q90). While health expenditure is strongly correlated with GDP per capita (r=0.95), its correlation with DEA efficiency scores is negative (r=-0.15), a pattern consistent with the mechanical structure of frontier efficiency ratios and diminishing marginal returns at higher resource levels.", style = "Normal")
doc <- body_add_par(doc, "Conclusion: These findings highlight the limitations of uniform policy prescriptions and underscore the need for quantile-specific strategies. The study contributes a reproducible, open-science framework for understanding and navigating the emerging post-2025 global health efficiency landscape.", style = "Normal")

# Charger les tableaux CSV existants si presents dans outputs/
add_csv_table <- function(doc, path, title_text) {
  doc <- body_add_par(doc, title_text, style = "heading 3")
  if (file.exists(path)) {
    tbl <- read.csv(path, stringsAsFactors = FALSE)
    doc <- body_add_table(doc, value = tbl, style = "table_template")
  } else {
    doc <- body_add_par(doc, paste0("[Table source file not found: ", path, "]"), style = "Normal")
  }
  doc
}

doc <- body_add_par(doc, "Key Empirical & Diagnostic Tables", style = "heading 2")
doc <- add_csv_table(doc, "outputs/qrf_vs_linear_qr_metrics.csv", "Table 4 / Table A: QRF vs Linear Quantile Regression Performance Metrics")
doc <- add_csv_table(doc, "outputs/imputation_summary_2025.csv", "Table 1: Missingness and Imputation Diagnostics (2025)")
doc <- add_csv_table(doc, "outputs/no_imputation_comparison.csv", "Robustness: Imputed vs Non-Imputed Frontier Comparison")

# Inserer toutes les figures harmonisees disponibles dans outputs/figures/
figs <- list(
  list(title = "Figure A: Correlation Matrix — Income, Health Spending, and Efficiency", file = "outputs/figures/spending_paradox_correlation.png"),
  list(title = "Figure D: Temporal Trajectory of Mean Efficiency (2000-2025)", file = "outputs/figures/temporal_trajectory.png"),
  list(title = "Figure C: Comparative Efficiency Trajectories (ALB, CAN, FRA, USA, 2000-2025)", file = "outputs/figures/comparative_trajectories.png"),
  list(title = "Appendix Figure 1: Efficiency Boxplot (2000-2025)", file = "outputs/figures/efficiency_boxplot.png"),
  list(title = "Appendix Figure 2: Global Efficiency Map", file = "outputs/figures/global_efficiency_map.png"),
  list(title = "Appendix Figure 3: Health Efficiency Clusters", file = "outputs/figures/clusters.png"),
  list(title = "Appendix Figure 4: Evolution of Health Efficiency by Quantiles (2000-2025)", file = "outputs/figures/evolution_health_efficiency_quantile.png"),
  list(title = "Appendix Figure 5: Density Distribution (Imputed vs Non-Imputed)", file = "outputs/figures/density_distribution_global_health_efficiency.png"),
  list(title = "Diagnostic Figure: Pre-Imputation Missingness Share in 2025", file = "outputs/figures/missingness_2025.png")
)

doc <- body_add_par(doc, "Harmonized Figures (Output-Oriented DEA Scale >= 1.0)", style = "heading 2")
for (fg in figs) {
  doc <- body_add_par(doc, fg$title, style = "heading 3")
  if (file.exists(fg$file)) {
    doc <- body_add_img(doc, src = fg$file, width = 6.2, height = 4.0)
  } else {
    doc <- body_add_par(doc, paste0("[Missing figure: ", fg$file, "]"), style = "Normal")
  }
}

print(doc, target = out_docx)
cat("Document genere avec succes :", out_docx, "\n")
