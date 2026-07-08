#############################################################
#
# File:
# 08_visualize_gate3.R
#
# Stage:
# 3.8 - Visualization
#
# Purpose:
# Produce the standard diagnostic plots for a Gate 3 run:
# the DQS/IPS/RS/GDS correlation matrix, the tier
# distribution, and a robustness-vs-predictive-power
# scatter coloured by tier.
#
# Inputs:
# ranked - final ranked data.table from Stage 3.7
#
# Outputs:
# output/gate3/plots/pillar_correlation.png
# output/gate3/plots/tier_distribution.png
# output/gate3/plots/robustness_vs_ips.png
#
# Returned object:
# named list of ggplot objects (also saved to disk as PNG)
#
# Algorithm:
# pillar_correlation - pairwise Pearson correlation of
#   DQS/IPS/RS/GDS, rendered as a geom_tile heatmap
# tier_distribution   - geom_col count of indicators per
#   tier, ordered A -> F
# robustness_vs_ips    - geom_point of RS vs IPS, coloured
#   by Tier, to visually spot indicators that predict well
#   but aren't robust (high IPS, low RS) - exactly the
#   pattern Gate 3 exists to catch
#
# Complexity:
# O(n) per plot
#
# Future improvements:
# Add an interactive plotly version for the Shiny dashboard
# once Gate 3 outputs are wired into it.
#
#############################################################

library(data.table)
library(ggplot2)

generate_gate3_plots <- function(ranked){

  dir.create("output/gate3/plots", recursive = TRUE, showWarnings = FALSE)

  plots <- list()

  #----------------------------------------
  # Pillar correlation matrix
  #----------------------------------------

  pillars <- ranked[, .(DQS, IPS, RS, GDS)]

  corr <- cor(pillars, use = "pairwise.complete.obs")

  corr_dt <- as.data.table(as.table(corr))

  setnames(corr_dt, c("PillarX", "PillarY", "Correlation"))

  plots$pillar_correlation <- ggplot(
    corr_dt,
    aes(x = PillarX, y = PillarY, fill = Correlation)
  ) +
    geom_tile() +
    geom_text(aes(label = round(Correlation, 2)), color = "white") +
    scale_fill_gradient2(low = "#4C72B0", mid = "white", high = "#C44E52", midpoint = 0) +
    labs(title = "Pillar Correlation Matrix (DQS / IPS / RS / GDS)", x = NULL, y = NULL) +
    theme_minimal()

  ggsave(
    "output/gate3/plots/pillar_correlation.png",
    plots$pillar_correlation, width = 6, height = 5
  )

  #----------------------------------------
  # Tier distribution
  #----------------------------------------

  tier_counts <- ranked[, .N, by = Tier]

  tier_counts[, Tier := factor(Tier, levels = c("A", "B", "C", "D", "E", "F"))]

  plots$tier_distribution <- ggplot(tier_counts, aes(x = Tier, y = N, fill = Tier)) +
    geom_col() +
    scale_fill_manual(values = c(
      A = "#2E7D32", B = "#66BB6A", C = "#FFC107",
      D = "#FB8C00", E = "#E64A19", F = "#B71C1C"
    )) +
    labs(title = "Indicator Count by GDS Tier", x = "Tier", y = "Count") +
    theme_minimal() +
    theme(legend.position = "none")

  ggsave(
    "output/gate3/plots/tier_distribution.png",
    plots$tier_distribution, width = 6, height = 5
  )

  #----------------------------------------
  # Robustness vs predictive power
  #----------------------------------------

  plots$robustness_vs_ips <- ggplot(ranked, aes(x = IPS, y = RS, color = Tier)) +
    geom_point(alpha = 0.7) +
    scale_color_manual(values = c(
      A = "#2E7D32", B = "#66BB6A", C = "#FFC107",
      D = "#FB8C00", E = "#E64A19", F = "#B71C1C"
    )) +
    labs(
      title = "Robustness (RS) vs Predictive Power (IPS)",
      x = "IPS (Gate 2)", y = "RS (Gate 3)"
    ) +
    theme_minimal()

  ggsave(
    "output/gate3/plots/robustness_vs_ips.png",
    plots$robustness_vs_ips, width = 7, height = 5
  )

  cat("\nStage 3.8 - 3 diagnostic plots written to output/gate3/plots/\n")

  return(plots)

}
