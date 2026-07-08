#############################################################
#
# File:
# 03_rank_consistency.R
#
# Stage:
# 3.3 - Rank Consistency
#
# Purpose:
# Measure how much an indicator's position (best to worst)
# agrees across the four independent model-type rankings
# built in Stage 3.2. Produces both a per-indicator score
# and a single framework-wide diagnostic (Kendall's W).
#
# Inputs:
# rank_matrix - wide data.table from Stage 3.2, with one
#               "<model_type>_Rank" column per model type
#
# Outputs:
# output/gate3/rank_consistency.csv       (per indicator)
# output/gate3/kendalls_w_summary.csv     (framework-wide)
#
# Returned object:
# list(per_indicator = <data.table with Indicator Code,
#      RankConsistency (0-1)>, kendalls_w = <single numeric,
#      0-1>)
#
# Algorithm:
# Per-indicator RankConsistency:
#   1. Take that indicator's rank from each model type
#   2. Compute the standard deviation of those ranks
#   3. Min-max normalise sd across all indicators and invert
#      (low spread -> high consistency), so RankConsistency
#      is 0-1 and comparable across indicators in this run
# Framework-wide Kendall's W (coefficient of concordance),
# computed only on indicators with a complete rank from
# every model type:
#   W = 12*S / (m^2 * (n^3 - n))
#   where m = number of raters (model types), n = number of
#   fully-ranked indicators, S = sum of squared deviations
#   of each indicator's summed rank from the mean summed
#   rank. W ranges 0 (no agreement) to 1 (perfect agreement).
#   Tie correction is not applied (see Future improvements).
#
# Complexity:
# O(n * m) for both the per-indicator score and Kendall's W
#
# Future improvements:
# Apply the standard tie-correction term to Kendall's W
# (needed because frank() in Stage 3.2 assigns average
# ranks on ties, which biases the uncorrected W slightly
# downward when ties are frequent).
#
#############################################################

library(data.table)

.minmax01 <- function(x){

  rng <- range(x, na.rm = TRUE)

  if(diff(rng) == 0) return(rep(0.5, length(x)))

  (x - rng[1]) / diff(rng)

}

calculate_rank_consistency <- function(rank_matrix){

  dt <- as.data.table(rank_matrix)

  rank_cols <- grep("_Rank$", names(dt), value = TRUE)

  if(length(rank_cols) < 2){

    stop("At least two model-type rank columns are required for rank consistency.")

  }

  #----------------------------------------
  # Per-indicator: normalised inverse rank spread
  #----------------------------------------

  rank_sd <- apply(dt[, ..rank_cols], 1, sd, na.rm = TRUE)

  per_indicator <- data.table(
    `Indicator Code` = dt$`Indicator Code`,
    rank_sd          = rank_sd
  )

  per_indicator[, RankConsistency := 1 - .minmax01(rank_sd)]

  per_indicator[is.na(RankConsistency), RankConsistency := 0]

  #----------------------------------------
  # Framework-wide Kendall's W
  #----------------------------------------

  complete <- dt[complete.cases(dt[, ..rank_cols])]

  m <- length(rank_cols)
  n <- nrow(complete)

  if(n < 3){

    warning("Fewer than 3 fully-ranked indicators - Kendall's W not computed.")

    kendalls_w <- NA_real_

  } else {

    R_i <- rowSums(complete[, ..rank_cols])

    R_bar <- mean(R_i)

    S <- sum((R_i - R_bar)^2)

    kendalls_w <- (12 * S) / (m^2 * (n^3 - n))

    kendalls_w <- min(max(kendalls_w, 0), 1)

  }

  #----------------------------------------
  # Persist outputs
  #----------------------------------------

  dir.create("output/gate3", recursive = TRUE, showWarnings = FALSE)

  fwrite(
    per_indicator[, .(`Indicator Code`, RankConsistency)],
    "output/gate3/rank_consistency.csv"
  )

  fwrite(
    data.table(
      metric = "Kendalls_W",
      value  = kendalls_w,
      n_indicators_used = n,
      n_raters = m
    ),
    "output/gate3/kendalls_w_summary.csv"
  )

  cat(
    "\nStage 3.3 - Rank consistency computed for", nrow(per_indicator),
    "indicators. Kendall's W (overall concordance):",
    round(kendalls_w, 3), "\n"
  )

  return(list(
    per_indicator = per_indicator[, .(`Indicator Code`, RankConsistency)],
    kendalls_w    = kendalls_w
  ))

}
