#############################################################
#
# File:
# 07_rank_final.R
#
# Stage:
# 3.7 - Final Ranking
#
# Purpose:
# Produce the definitive GIAF v2.0 leaderboard: every
# indicator sorted by GDS, with its full DQS/IPS/RS/GDS/Tier
# breakdown, plus the standard top-N leaderboard exports.
#
# Inputs:
# gds - data.table from Stage 3.6 (Indicator Code,
#       Indicator Name, DQS, IPS, RS, GDS, Tier)
#
# Outputs:
# output/gate3/ranked_final.csv
# output/gate3/top100_final.csv
# output/gate3/top50_final.csv
# output/gate3/top25_final.csv
# output/gate3/top10_final.csv
#
# Returned object:
# data.table, GDS-ranked, with a Rank column
#
# Algorithm:
# Sort descending by GDS, assign Rank = seq_len(.N), slice.
#
# Complexity:
# O(n log n) for the sort
#
# Future improvements:
# Add tie-breaking on IPS then DQS when GDS values are
# equal, so the final leaderboard is fully deterministic.
#
#############################################################

library(data.table)

rank_final_indicators <- function(gds){

  ranked <- copy(as.data.table(gds))

  setorder(ranked, -GDS)

  ranked[, Rank := .I]

  setcolorder(
    ranked,
    c("Rank", "Indicator Code", "Indicator Name", "DQS", "IPS", "RS", "GDS", "Tier")
  )

  dir.create("output/gate3", recursive = TRUE, showWarnings = FALSE)

  fwrite(ranked, "output/gate3/ranked_final.csv")

  cuts <- c(100, 50, 25, 10)

  for(n in cuts){

    fwrite(head(ranked, n), sprintf("output/gate3/top%d_final.csv", n))

  }

  cat(
    "\nStage 3.7 - Final ranking exported for", nrow(ranked),
    "indicators. Top cuts:", paste(cuts, collapse = ", "), "\n"
  )

  return(ranked)

}
