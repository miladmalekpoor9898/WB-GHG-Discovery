#############################################################
#
# File:
# 12_rank_indicators.R
#
# Stage:
# 2.12 - Ranking Engine
#
# Purpose:
# Rank all scored indicators by IPS and export leaderboard
# CSVs at several cutoffs.
#
# Inputs:
# ips_scores - data.table from Stage 2.11 (must include
#              `Indicator Code` and IPS)
# candidates - data.table from Stage 2.1/2.2, used to attach
#              Indicator Name and DQS for context
#
# Outputs:
# output/gate2/ranked_indicators.csv
# output/gate2/top100_indicators.csv
# output/gate2/top50_indicators.csv
# output/gate2/top25_indicators.csv
# output/gate2/top10_indicators.csv
#
# Returned object:
# data.table, IPS-ranked, with a Rank column
#
# Algorithm:
# Left-join IPS scores to candidate metadata, sort
# descending by IPS, assign Rank = seq_len(.N), slice.
#
# Complexity:
# O(n log n) for the sort
#
# Future improvements:
# Add tie-breaking on DQS when IPS scores are equal, so the
# leaderboard is fully deterministic across runs.
#
#############################################################

library(data.table)

rank_indicators <- function(ips_scores, candidates){

  meta <- candidates[, .(`Indicator Code`, `Indicator Name`, DQS)]

  ranked <- merge(ips_scores, meta, by = "Indicator Code", all.x = TRUE)

  setorder(ranked, -IPS)

  ranked[, Rank := .I]

  setcolorder(
    ranked,
    c("Rank", "Indicator Code", "Indicator Name", "DQS", "IPS",
      setdiff(names(ranked), c("Rank", "Indicator Code", "Indicator Name", "DQS", "IPS")))
  )

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  fwrite(ranked, "output/gate2/ranked_indicators.csv")

  cuts <- c(100, 50, 25, 10)

  for(n in cuts){

    fwrite(
      head(ranked, n),
      sprintf("output/gate2/top%d_indicators.csv", n)
    )

  }

  cat("\nStage 2.12 - Ranked", nrow(ranked), "indicators. Top cuts exported:",
      paste(cuts, collapse = ", "), "\n")

  return(ranked)

}
