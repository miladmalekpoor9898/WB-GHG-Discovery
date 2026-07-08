#############################################################
#
# File:
# 09_cross_validate.R
#
# Stage:
# 2.9 - Cross Validation
#
# Purpose:
# Rolling-origin (expanding window) time-series cross
# validation over the training years. Random k-fold is
# never used, since it would leak future years into past
# training folds.
#
# Inputs:
# train        - training split data.table (Predictor,
#                Target, Year)
# initial_years - size of the first training window in
#                 distinct years (default 10)
# horizon       - number of years validated per fold
#                 (default 2)
# step          - years advanced between folds (default 2)
#
# Outputs:
# none (in-memory only)
#
# Returned object:
# data.table with one row per (model_type, fold) containing
# RMSE, MAE, R2, MAPE for that fold's held-out years
#
# Algorithm:
# 1. Order distinct years ascending
# 2. Fold k trains on years[1 : initial_years + (k-1)*step]
#    and validates on the next `horizon` years
# 3. Slide forward by `step` years until the window would
#    exceed the available years
# 4. Fit all four Stage 2.8 models on each fold's training
#    slice, score on the fold's validation slice
#
# Complexity:
# O(folds * model_training_cost)
#
# Future improvements:
# Parallelise folds with future.apply::future_lapply(), since
# each fold is fully independent once the fold boundaries are
# computed.
#
#############################################################

library(data.table)

source("R/gate2/08_train_models.R")
source("R/gate2/10_evaluate_models.R")

make_rolling_folds <- function(
    years,
    initial_years = 10,
    horizon = 2,
    step = 2
){

  years <- sort(unique(years))

  folds <- list()

  start_idx <- initial_years

  fold_id <- 1

  while(start_idx + horizon <= length(years)){

    train_years <- years[1:start_idx]

    val_years   <- years[(start_idx + 1):(start_idx + horizon)]

    folds[[fold_id]] <- list(
      fold        = fold_id,
      train_years = train_years,
      val_years   = val_years
    )

    fold_id   <- fold_id + 1
    start_idx <- start_idx + step

  }

  return(folds)

}

rolling_origin_cv <- function(
    train,
    initial_years = 10,
    horizon = 2,
    step = 2,
    seed = 42
){

  train <- as.data.table(train)

  folds <- make_rolling_folds(train$Year, initial_years, horizon, step)

  if(length(folds) == 0){

    warning("Not enough distinct training years for rolling-origin CV.")

    return(data.table())

  }

  results <- list()

  for(f in folds){

    fold_train <- train[Year %in% f$train_years]
    fold_val   <- train[Year %in% f$val_years]

    if(nrow(fold_train) < 10 || nrow(fold_val) < 2) next

    models <- train_models(fold_train, seed = seed)

    for(model_type in names(models)){

      preds <- predict_model(models[[model_type]], model_type, fold_val)

      metrics <- evaluate_predictions(fold_val$Target, preds)

      results[[length(results) + 1]] <- data.table(
        fold       = f$fold,
        model_type = model_type,
        n_train    = nrow(fold_train),
        n_val      = nrow(fold_val),
        RMSE       = metrics$RMSE,
        MAE        = metrics$MAE,
        R2         = metrics$R2,
        MAPE       = metrics$MAPE
      )

    }

  }

  return(rbindlist(results))

}
