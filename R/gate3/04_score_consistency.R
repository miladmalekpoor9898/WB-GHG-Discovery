#############################################################
#
# File:
# 04_score_consistency.R
#
# Stage:
# 3.4 - Score Consistency
#
# Purpose:
# Measure how tightly clustered an indicator's raw test-R2
# values are across the four model types. This is
# deliberately kept separate from Gate 2's CV-fold Stability
# pillar (which measured fold-to-fold noise within a single
# model run) - here the question is purely "do independent
# algorithms agree on how good this indicator is?"
#
# Inputs:
# rank_matrix - wide data.table from Stage 3.2, with one
#               "<model_type>_R2" column per model type
#
# Outputs:
# output/gate3/score_consistency.csv
#
# Returned object:
# data.table with Indicator Code, ScoreConsistency (0-1)
#
# Algorithm:
# 1. Clip each model's R2 to [0, 1] (a negative R2 means
#    "worse than predicting the mean" - treat it as 0 skill
#    rather than let it distort the coefficient of variation)
# 2. Per indicator, compute coefficient of variation:
#    cv = sd(R2) / mean(R2) across the available model types
# 3. ScoreConsistency = 1 - clip(cv, 0, 1)
#    (low relative spread across models -> high consistency)
# Indicators scored by fewer than 2 model types cannot have
# a consistency score and are set to 0.
#
# Complexity:
# O(n * m)
#
# Future improvements:
# Weight each model type's contribution to the CV by how
# reliable that model type has historically been (e.g. via
# Gate 2's own CV stability for that model), instead of
# treating all 4 models as equally weighted observations.
#
#############################################################

library(data.table)

.clip01 <- function(x) pmin(pmax(x, 0), 1)

calculate_score_consistency <- function(rank_matrix){

  dt <- as.data.table(rank_matrix)

  r2_cols <- grep("_R2$", names(dt), value = TRUE)

  if(length(r2_cols) < 2){

    stop("At least two model-type R2 columns are required for score consistency.")

  }

  clipped <- copy(dt[, ..r2_cols])

  for(col in r2_cols) clipped[, (col) := .clip01(get(col))]

  n_available <- apply(clipped, 1, function(x) sum(!is.na(x)))

  means <- apply(clipped, 1, mean, na.rm = TRUE)
  sds   <- apply(clipped, 1, sd,   na.rm = TRUE)

  cv <- ifelse(
    n_available >= 2 & means > 0,
    sds / means,
    NA_real_
  )

  score_consistency <- data.table(
    `Indicator Code` = dt$`Indicator Code`,
    ScoreConsistency = 1 - .clip01(cv)
  )

  score_consistency[is.na(ScoreConsistency), ScoreConsistency := 0]

  dir.create("output/gate3", recursive = TRUE, showWarnings = FALSE)

  fwrite(score_consistency, "output/gate3/score_consistency.csv")

  cat(
    "\nStage 3.4 - Score consistency computed for",
    nrow(score_consistency), "indicators.\n"
  )

  return(score_consistency)

}
