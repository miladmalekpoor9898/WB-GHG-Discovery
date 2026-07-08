#############################################################
#
# File:
# 02_build_rank_matrix.R
#
# Stage:
# 3.2 - Per-Algorithm Rank Matrix
#
# Purpose:
# For every model type independently (MLR, RF, DT, ANN),
# rank all indicators by their test-set R2. This produces
# four parallel leaderboards that Stage 3.3/3.4 compare
# against each other to measure cross-algorithm agreement.
#
# Inputs:
# performance - data.table from Stage 3.1 (Indicator Code,
#               model_type, split, R2), or the full Gate 2
#               model_performance.csv
#
# Outputs:
# output/gate3/algorithm_rank_matrix.csv
#
# Returned object:
# wide data.table: Indicator Code, <model_type>_R2,
# <model_type>_Rank for each of the 4 model types
# (rank 1 = best/highest test R2; NA R2 -> NA rank, not
# ranked)
#
# Algorithm:
# 1. Filter to split == "test"
# 2. Pivot model_type into columns (one R2 column per model)
# 3. Rank each model's R2 column independently, descending,
#    with ties averaged (frank(..., ties.method = "average"))
#
# Complexity:
# O(n log n) per model type, for the ranking sort
#
# Future improvements:
# Weight ranks by each model's own cross-validated
# reliability (e.g. downweight ANN ranks on indicators
# where ANN training failed to converge) rather than
# treating all 4 model types as equally trustworthy raters.
#
#############################################################

library(data.table)

build_rank_matrix <- function(performance){

  dt <- as.data.table(performance)

  if("split" %in% names(dt)){

    dt <- dt[split == "test"]

  }

  wide <- dcast(
    dt[!is.na(R2)],
    `Indicator Code` ~ model_type,
    value.var = "R2"
  )

  model_types <- setdiff(names(wide), "Indicator Code")

  for(m in model_types){

    setnames(wide, m, paste0(m, "_R2"))

    rank_col <- paste0(m, "_Rank")

    r2_col <- paste0(m, "_R2")

    wide[, (rank_col) := frank(-get(r2_col), ties.method = "average", na.last = "keep")]

  }

  dir.create("output/gate3", recursive = TRUE, showWarnings = FALSE)

  fwrite(wide, "output/gate3/algorithm_rank_matrix.csv")

  cat(
    "\nStage 3.2 - Rank matrix built for", nrow(wide),
    "indicators across", length(model_types), "model types.\n"
  )

  return(wide)

}
