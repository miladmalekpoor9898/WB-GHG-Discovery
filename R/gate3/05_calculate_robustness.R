#############################################################
#
# File:
# 05_calculate_robustness.R
#
# Stage:
# 3.5 - Robustness Score (RS)
#
# Purpose:
# Combine rank consistency (Stage 3.3) and score consistency
# (Stage 3.4) into a single 0-100 Robustness Score per
# indicator.
#
# Inputs:
# rank_consistency  - data.table from Stage 3.3
#                     (Indicator Code, RankConsistency)
# score_consistency - data.table from Stage 3.4
#                     (Indicator Code, ScoreConsistency)
# weight_rank        - weight on RankConsistency (default 0.5)
# weight_score        - weight on ScoreConsistency (default 0.5)
#
# Outputs:
# output/gate3/robustness_scores.csv
#
# Returned object:
# data.table with Indicator Code, RankConsistency,
# ScoreConsistency, RS (0-100)
#
# Algorithm:
# RS = 100 * (weight_rank * RankConsistency +
#             weight_score * ScoreConsistency)
#
# Complexity:
# O(n)
#
# Future improvements:
# Let the rank/score weighting be tuned against a held-out
# set of indicators with known ground-truth GHG relevance,
# once one is available, rather than a fixed 50/50 split.
#
#############################################################

library(data.table)

calculate_robustness <- function(
    rank_consistency,
    score_consistency,
    weight_rank  = 0.5,
    weight_score = 0.5
){

  if(round(weight_rank + weight_score, 6) != 1){

    stop("weight_rank + weight_score must sum to 1.")

  }

  rs <- merge(
    rank_consistency,
    score_consistency,
    by = "Indicator Code",
    all = TRUE
  )

  for(col in c("RankConsistency", "ScoreConsistency")){

    rs[is.na(get(col)), (col) := 0]

  }

  rs[, RS := round(
    100 * (weight_rank * RankConsistency + weight_score * ScoreConsistency),
    2
  )]

  dir.create("output/gate3", recursive = TRUE, showWarnings = FALSE)

  fwrite(rs, "output/gate3/robustness_scores.csv")

  cat("\nStage 3.5 - Robustness Score calculated for", nrow(rs), "indicators.\n")

  return(rs)

}
