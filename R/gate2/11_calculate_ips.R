#############################################################
#
# File:
# 11_calculate_ips.R
#
# Stage:
# 2.11 - Indicator Predictive Score (IPS)
#
# Purpose:
# Combine test-set accuracy, cross-fold stability,
# train->test generalisation, and cross-validation
# performance into one composite 0-100 score per indicator.
#
# Inputs:
# performance - data.table from Stage 2.10 (per indicator,
#               model_type, split)
# cv_results  - data.table from Stage 2.9 (per indicator,
#               model_type, fold)
#
# Outputs:
# none (in-memory only; calculate_IPS_all writes
# output/gate2/ips_scores.csv)
#
# Returned object:
# data.table with one row per indicator: Accuracy,
# Stability, Generalization, CVPerformance, IPS (0-100)
#
# Algorithm:
# For each indicator (averaged across its 4 models):
# - Accuracy       = normalised test-set R2, clipped to
#                     [0, 1] (negative R2 -> 0)
# - Stability       = 1 - coefficient of variation of CV
#                     fold R2 (higher = more consistent
#                     across folds)
# - Generalization  = 1 - |validation R2 - test R2|
#                     (penalises indicators that only work
#                     on one split)
# - CVPerformance   = mean CV fold R2, clipped to [0, 1]
# IPS = 100 * (0.40*Accuracy + 0.20*Stability +
#              0.20*Generalization + 0.20*CVPerformance)
#
# Complexity:
# O(n) in the number of (indicator, model) performance rows
#
# Future improvements:
# Let the pillar weights be configured per Gate 2 run
# instead of hard-coded, so future users can emphasise
# stability over raw accuracy (or vice versa).
#
#############################################################

library(data.table)

.clip01 <- function(x) pmin(pmax(x, 0), 1)

calculate_IPS <- function(performance, cv_results){

  #----------------------------------------
  # Accuracy: mean test-set R2 across models
  #----------------------------------------

  accuracy <- performance[
    split == "test" & !is.na(R2),
    .(Accuracy = mean(.clip01(R2))),
    by = `Indicator Code`
  ]

  #----------------------------------------
  # Generalization: 1 - |val R2 - test R2|
  #----------------------------------------

  wide <- dcast(
    performance[!is.na(R2)],
    `Indicator Code` + model_type ~ split,
    value.var = "R2"
  )

  if(!"validation" %in% names(wide)) wide[, validation := NA_real_]
  if(!"test" %in% names(wide))       wide[, test := NA_real_]

  wide[, Gen := 1 - abs(.clip01(validation) - .clip01(test))]

  generalization <- wide[
    !is.na(Gen),
    .(Generalization = mean(Gen)),
    by = `Indicator Code`
  ]

  #----------------------------------------
  # Stability & CV performance from rolling CV
  #----------------------------------------

  if(is.null(cv_results) || nrow(cv_results) == 0){

    stability     <- data.table(`Indicator Code` = character(), Stability = numeric())
    cv_performance <- data.table(`Indicator Code` = character(), CVPerformance = numeric())

  } else {

    cv_by_ind <- cv_results[
      !is.na(R2),
      .(mean_r2 = mean(.clip01(R2)), sd_r2 = sd(.clip01(R2))),
      by = `Indicator Code`
    ]

    cv_by_ind[, cv_coef := fifelse(
      mean_r2 == 0 | is.na(sd_r2), 0, sd_r2 / mean_r2
    )]

    stability <- cv_by_ind[, .(
      `Indicator Code`,
      Stability = .clip01(1 - cv_coef)
    )]

    cv_performance <- cv_by_ind[, .(
      `Indicator Code`,
      CVPerformance = mean_r2
    )]

  }

  #----------------------------------------
  # Merge pillars
  #----------------------------------------

  scores <- Reduce(
    function(x, y) merge(x, y, by = "Indicator Code", all = TRUE),
    list(accuracy, stability, generalization, cv_performance)
  )

  for(col in c("Accuracy", "Stability", "Generalization", "CVPerformance")){

    scores[is.na(get(col)), (col) := 0]

  }

  scores[, IPS := round(
    100 * (
      0.40 * Accuracy +
      0.20 * Stability +
      0.20 * Generalization +
      0.20 * CVPerformance
    ),
    2
  )]

  setorder(scores, -IPS)

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  fwrite(scores, "output/gate2/ips_scores.csv")

  cat("\nStage 2.11 - IPS calculated for", nrow(scores), "indicators.\n")

  return(scores)

}
