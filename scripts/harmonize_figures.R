suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
})

fig_dir <- "outputs/figures"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

panel_candidates <- c(
  "outputs/panel_with_efficiency.csv",
  "outputs/final_efficiency_panel.csv",
  "data/processed/master_database.csv",
  "outputs/master_database_imputed.csv"
)
panel_path <- panel_candidates[file.exists(panel_candidates)][1]

if (!is.na(panel_path)) {
  df <- read_csv(panel_path, show_col_types = FALSE)
  names(df) <- tolower(names(df))

  dea_col <- intersect(c("dea_bc", "dea_score_bc", "eff_bc", "dea_score", "dea_raw"), names(df))[1]
  df$dea_out <- if (max(df[[dea_col]], na.rm = TRUE) <= 1.0001 && min(df[[dea_col]], na.rm = TRUE) > 0) {
    1 / df[[dea_col]]
  } else {
    df[[dea_col]]
  }

  sel_iso <- c("ALB", "CAN", "FRA", "USA")
  if (all(c("iso3", "year") %in% names(df))) {
    p_comp <- df %>%
      filter(iso3 %in% sel_iso, year >= 2000, year <= 2025) %>%
      ggplot(aes(x = year, y = dea_out, color = iso3)) +
      geom_line(linewidth = 1.1) +
      geom_vline(xintercept = 2020, linetype = "dotted", color = "darkred", linewidth = 0.8) +
      scale_y_continuous(limits = c(1.0, NA)) +
      labs(
        title = "Comparative Efficiency Trajectories (2000-2025)",
        subtitle = "Output-oriented bias-corrected DEA score (1.00 = efficiency frontier)",
        x = "Year",
        y = "DEA Bias-Corrected Score (>= 1)",
        color = "Country (ISO3)"
      ) +
      theme_minimal(base_size = 12)
    ggsave(file.path(fig_dir, "comparative_trajectories.png"), p_comp, width = 9, height = 5, dpi = 300)
  }

  p_temp <- df %>%
    filter(year >= 2000, year <= 2025) %>%
    group_by(year) %>%
    summarise(mean_eff = mean(dea_out, na.rm = TRUE), .groups = "drop") %>%
    ggplot(aes(x = year, y = mean_eff)) +
    geom_line(color = "#4A777A", linewidth = 1.1) +
    geom_smooth(method = "loess", se = TRUE, color = "blue", fill = "#ADD8E6", alpha = 0.35) +
    labs(
      title = "Temporal Trajectory of Efficiency (2000-2025)",
      subtitle = "Annual cross-country mean output-oriented DEA score (1.00 = frontier)",
      x = "Year",
      y = "Mean DEA Bias-Corrected Score (>= 1)"
    ) +
    theme_minimal(base_size = 12)
  ggsave(file.path(fig_dir, "temporal_trajectory.png"), p_temp, width = 8, height = 6, dpi = 300)

  p_box <- df %>%
    filter(year >= 2000, year <= 2025) %>%
    ggplot(aes(x = factor(year), y = dea_out)) +
    geom_boxplot(fill = "grey85", outlier.alpha = 0.45, outlier.size = 1.4) +
    scale_y_continuous(limits = c(1.0, NA)) +
    labs(
      title = "Distribution of Output-Oriented DEA Efficiency Scores (2000-2025)",
      x = "Year",
      y = "DEA Bias-Corrected Score (>= 1)"
    ) +
    theme_minimal(base_size = 11) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(fig_dir, "efficiency_boxplot.png"), p_box, width = 9, height = 6, dpi = 300)

  q_panel <- df %>%
    filter(year >= 2000, year <= 2025) %>%
    group_by(year) %>%
    summarise(
      `Low Efficiency Tail (q=0.10)` = quantile(dea_out, 0.10, na.rm = TRUE),
      `Median (q=0.50)` = quantile(dea_out, 0.50, na.rm = TRUE),
      `Upper Inefficiency Tail (q=0.90)` = quantile(dea_out, 0.90, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    pivot_longer(-year, names_to = "Quantile", values_to = "Score")

  p_quant <- ggplot(q_panel, aes(x = year, y = Score, color = Quantile, linetype = Quantile)) +
    geom_line(linewidth = 1.1) +
    scale_y_continuous(limits = c(1.0, NA)) +
    labs(
      title = "Evolution of Health Efficiency by Quantiles (2000-2025)",
      subtitle = "Cross-country quantiles of output-oriented DEA score (1.00 = frontier)",
      x = "Year",
      y = "DEA Bias-Corrected Score (>= 1)"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
  ggsave(file.path(fig_dir, "evolution_health_efficiency_quantile.png"), p_quant, width = 9, height = 5.5, dpi = 300)

  no_imp_path <- "outputs/no_imputation_comparison.csv"
  if (file.exists(no_imp_path)) {
    ni_df <- read_csv(no_imp_path, show_col_types = FALSE) %>% filter(!is.na(mean_dea_bc))
    p_dens <- ggplot(ni_df, aes(x = mean_dea_bc, fill = dataset)) +
      geom_density(alpha = 0.45) +
      labs(
        title = "Density Distribution of Global Health Efficiency (DEA Bias-Corrected Means)",
        x = "Annual Mean DEA Bias-Corrected Score (>= 1)",
        y = "Density",
        fill = "Sample"
      ) +
      theme_minimal(base_size = 12)
    ggsave(file.path(fig_dir, "density_distribution_global_health_efficiency.png"), p_dens, width = 9, height = 5, dpi = 300)
  }
}
