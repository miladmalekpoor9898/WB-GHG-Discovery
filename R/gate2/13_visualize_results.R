#############################################################
#
# File:
# 13_visualize_results.R
#
# Stage:
# 2.13 - Visualization
#
# Purpose:
# Produce the standard diagnostic plots for a Gate 2 run:
# performance distribution, IPS histogram, top-indicator
# bar chart, and the DQS-vs-IPS correlation scatter.
#
# Inputs:
# ranked      - ranked indicator data.table from Stage 2.12
# performance - model performance data.table from Stage 2.10
#
# Outputs:
# output/gate2/plots/performance_distribution.png
# output/gate2/plots/ips_histogram.png
# output/gate2/plots/top_indicators.png
# output/gate2/plots/dqs_vs_ips.png
#
# Returned object:
# named list of ggplot objects (also saved to disk as PNG)
#
# Algorithm:
# Standard ggplot2 geoms (boxplot, histogram, bar, point +
# smooth) with minimal theming so the framework has no hard
# dependency on a custom theme package.
#
# Complexity:
# O(n) per plot
#
# Future improvements:
# Add an interactive plotly version of each chart once the
# Shiny dashboard module consumes Gate 2 outputs directly.
#
#############################################################

library(data.table)
library(ggplot2)

generate_gate2_plots <- function(ranked, performance){

  dir.create("output/gate2/plots", recursive = TRUE, showWarnings = FALSE)

  plots <- list()

  #----------------------------------------
  # Performance distribution (test R2 by model type)
  #----------------------------------------

  plots$performance_distribution <- ggplot(
    performance[split == "test" & !is.na(R2)],
    aes(x = model_type, y = R2)
  ) +
    geom_boxplot(fill = "#4C72B0", alpha = 0.6) +
    labs(
      title = "Test-Set R2 Distribution by Model Type",
      x = "Model", y = expression(R^2)
    ) +
    theme_minimal()

  ggsave(
    "output/gate2/plots/performance_distribution.png",
    plots$performance_distribution, width = 7, height = 5
  )

  #----------------------------------------
  # IPS histogram
  #----------------------------------------

  plots$ips_histogram <- ggplot(ranked, aes(x = IPS)) +
    geom_histogram(bins = 30, fill = "#55A868", alpha = 0.8) +
    labs(
      title = "Distribution of Indicator Predictive Scores (IPS)",
      x = "IPS (0-100)", y = "Count"
    ) +
    theme_minimal()

  ggsave(
    "output/gate2/plots/ips_histogram.png",
    plots$ips_histogram, width = 7, height = 5
  )

  #----------------------------------------
  # Top indicators
  #----------------------------------------

  top10 <- head(ranked, 10)

  plots$top_indicators <- ggplot(
    top10,
    aes(x = reorder(`Indicator Code`, IPS), y = IPS)
  ) +
    geom_col(fill = "#C44E52") +
    coord_flip() +
    labs(
      title = "Top 10 Indicators by IPS",
      x = NULL, y = "IPS (0-100)"
    ) +
    theme_minimal()

  ggsave(
    "output/gate2/plots/top_indicators.png",
    plots$top_indicators, width = 8, height = 5
  )

  #----------------------------------------
  # DQS vs IPS correlation
  #----------------------------------------

  plots$dqs_vs_ips <- ggplot(ranked, aes(x = DQS, y = IPS)) +
    geom_point(alpha = 0.5, color = "#4C72B0") +
    geom_smooth(method = "lm", se = TRUE, color = "#C44E52") +
    labs(
      title = "Data Quality Score vs Indicator Predictive Score",
      x = "DQS (Gate 1)", y = "IPS (Gate 2)"
    ) +
    theme_minimal()

  ggsave(
    "output/gate2/plots/dqs_vs_ips.png",
    plots$dqs_vs_ips, width = 7, height = 5
  )

  cat("\nStage 2.13 - 4 diagnostic plots written to output/gate2/plots/\n")

  return(plots)

}
