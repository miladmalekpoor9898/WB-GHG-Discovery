#############################################################
#
# File:
# 06_consensus_engine.R
#
# Stage:
# 3.6 - Consensus Engine (Global Data Score)
#
# Purpose:
# Combine the three independent pillars - Data Quality
# (Gate 1), Predictive Power (Gate 2), and Robustness
# (Gate 3) - into a single Global Data Score (GDS), and
# classify every indicator into an A-F tier.
#
# Inputs:
# meta        - data.table from Stage 3.1
#               (Indicator Code, Indicator Name, DQS, IPS)
# robustness  - data.table from Stage 3.5
#               (Indicator Code, RS)
# weight_dqs / weight_ips / weight_rs - pillar weights,
#               default 0.40 / 0.35 / 0.25 (quality-heavy)
#
# Outputs:
# output/gate3/gds_scores.csv
#
# Returned object:
# data.table with Indicator Code, Indicator Name, DQS, IPS,
# RS, GDS (0-100), Tier (A-F)
#
# Algorithm:
# GDS = weight_dqs*DQS + weight_ips*IPS + weight_rs*RS
# (DQS, IPS, and RS are all already 0-100 scales, so this is
# a direct weighted average - no re-normalisation needed)
#
# Tier thresholds (fixed 6-tier scale):
#   A: GDS >= 90   B: GDS >= 80   C: GDS >= 70
#   D: GDS >= 60   E: GDS >= 50   F: GDS <  50
#
# Complexity:
# O(n)
#
# Future improvements:
# Make tier thresholds configurable per run (e.g. quantile-
# based cutoffs) rather than fixed absolute values, so the
# tier distribution adapts if the overall indicator pool's
# quality shifts across future WDI vintages.
#
#############################################################

library(data.table)

.assign_tier <- function(gds){

  fcase(
    gds >= 90, "A",
    gds >= 80, "B",
    gds >= 70, "C",
    gds >= 60, "D",
    gds >= 50, "E",
    default   = "F"
  )

}

calculate_consensus <- function(
    meta,
    robustness,
    weight_dqs = 0.40,
    weight_ips = 0.35,
    weight_rs  = 0.25
){

  if(round(weight_dqs + weight_ips + weight_rs, 6) != 1){

    stop("weight_dqs + weight_ips + weight_rs must sum to 1.")

  }

  gds <- merge(
    meta[, .(`Indicator Code`, `Indicator Name`, DQS, IPS)],
    robustness[, .(`Indicator Code`, RS)],
    by = "Indicator Code",
    all.x = TRUE
  )

  for(col in c("DQS", "IPS", "RS")){

    gds[is.na(get(col)), (col) := 0]

  }

  gds[, GDS := round(
    weight_dqs * DQS + weight_ips * IPS + weight_rs * RS,
    2
  )]

  gds[, Tier := .assign_tier(GDS)]

  dir.create("output/gate3", recursive = TRUE, showWarnings = FALSE)

  fwrite(gds, "output/gate3/gds_scores.csv")

  tier_counts <- gds[, .N, by = Tier][order(Tier)]

  cat("\nStage 3.6 - Consensus Engine (GDS) calculated for", nrow(gds), "indicators.\n")
  cat("Tier distribution:\n")

  print(tier_counts)

  return(gds)

}
