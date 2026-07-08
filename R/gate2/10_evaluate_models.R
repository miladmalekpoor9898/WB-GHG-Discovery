#############################################################
#
# File:
# 10_evaluate_models.R
#
# Stage:
# 2.10 - Performance Evaluation
#
# Purpose:
# Compute standard regression performance metrics for a set
# of predictions against ground truth.
#
# Inputs:
# actual    - numeric vector of observed Target values
# predicted - numeric vector of predicted Target values
# n_params  - number of estimated parameters, used only for
#             Adjusted R2 (default 1, i.e. the single
#             Predictor coefficient plus intercept)
#
# Outputs:
# none (in-memory only)
#
# Returned object:
# evaluate_predictions() -> list(RMSE, MAE, R2, MAPE,
#   AdjR2)
# evaluate_all() -> data.table, one row per (indicator,
#   model_type, split) with all metrics, written to
#   output/gate2/model_performance.csv
#
# Algorithm:
# RMSE  - sqrt(mean((actual - predicted)^2))
# MAE   - mean(abs(actual - predicted))
# R2    - 1 - SS_res / SS_tot
# MAPE  - mean(abs((actual - predicted) / actual)) * 100,
#         rows with actual == 0 excluded to avoid division
#         by zero
# AdjR2 - 1 - (1 - R2) * (n - 1) / (n - n_params - 1),
#         NA when n <= n_params + 1
#
# Complexity:
# O(n)
#
# Future improvements:
# Add prediction-interval / calibration diagnostics once
# Gate 3 needs uncertainty estimates, not just point
# accuracy.
#
#############################################################

library(data.table)

evaluate_predictions <- function(actual, predicted, n_params = 1){

  valid <- is.finite(actual) & is.finite(predicted)

  actual    <- actual[valid]
  predicted <- predicted[valid]

  n <- length(actual)

  if(n == 0){

    return(list(RMSE = NA_real_, MAE = NA_real_, R2 = NA_real_,
                MAPE = NA_real_, AdjR2 = NA_real_))

  }

  errors <- actual - predicted

  rmse <- sqrt(mean(errors^2))

  mae <- mean(abs(errors))

  ss_res <- sum(errors^2)
  ss_tot <- sum((actual - mean(actual))^2)

  r2 <- if(ss_tot == 0) NA_real_ else 1 - (ss_res / ss_tot)

  mape_idx <- actual != 0

  mape <- if(any(mape_idx)){

    mean(abs(errors[mape_idx] / actual[mape_idx])) * 100

  } else {

    NA_real_

  }

  adj_r2 <- if(!is.na(r2) && n > n_params + 1){

    1 - (1 - r2) * (n - 1) / (n - n_params - 1)

  } else {

    NA_real_

  }

  return(list(
    RMSE  = round(rmse, 4),
    MAE   = round(mae, 4),
    R2    = round(r2, 4),
    MAPE  = round(mape, 4),
    AdjR2 = round(adj_r2, 4)
  ))

}

#----------------------------------------------------------
# Evaluate all trained models for all indicators against the
# validation and test splits. Independent per indicator,
# safe for future_lapply()/furrr::future_map().
#----------------------------------------------------------

evaluate_all <- function(fitted_models, splits){

  indicators <- names(fitted_models)

  rows <- list()

  for(ind in indicators){

    models <- fitted_models[[ind]]

    split  <- splits[[ind]]

    for(model_type in names(models)){

      for(split_name in c("validation", "test")){

        eval_data <- split[[split_name]]

        if(is.null(eval_data) || nrow(eval_data) == 0) next

        preds <- predict_model(models[[model_type]], model_type, eval_data)

        metrics <- evaluate_predictions(eval_data$Target, preds)

        rows[[length(rows) + 1]] <- data.table(
          `Indicator Code` = ind,
          model_type       = model_type,
          split            = split_name,
          n                = nrow(eval_data),
          RMSE             = metrics$RMSE,
          MAE              = metrics$MAE,
          R2               = metrics$R2,
          MAPE             = metrics$MAPE,
          AdjR2            = metrics$AdjR2
        )

      }

    }

  }

  performance <- rbindlist(rows)

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  fwrite(performance, "output/gate2/model_performance.csv")

  cat("\nStage 2.10 - Performance evaluation written for",
      length(indicators), "indicators.\n")

  return(performance)

}
