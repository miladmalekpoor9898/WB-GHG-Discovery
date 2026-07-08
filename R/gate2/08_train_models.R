#############################################################
#
# File:
# 08_train_models.R
#
# Stage:
# 2.8 - Model Training
#
# Purpose:
# Train four independent univariate baseline models
# (Target ~ Predictor) per candidate indicator: Multiple
# Linear Regression, Random Forest, Decision Tree, and a
# single-hidden-layer Artificial Neural Network. No
# multivariate models at this stage.
#
# Inputs:
# train - training split data.table (Predictor, Target)
#
# Outputs:
# none (in-memory only)
#
# Returned object:
# named list of fitted model objects:
# list(mlr, rf, dt, ann)
#
# Algorithm:
# mlr - stats::lm(Target ~ Predictor)
# rf  - ranger::ranger(Target ~ Predictor)
# dt  - rpart::rpart(Target ~ Predictor)
# ann - nnet::nnet(Target ~ Predictor, size = 5,
#       linout = TRUE) for regression output
#
# Complexity:
# Dominated by Random Forest, O(trees * n log n)
#
# Future improvements:
# Add hyperparameter tuning (mtry/ntree for RF, cp for the
# tree, size/decay for the ANN) via the validation split
# once single-predictor baselines are validated.
#
#############################################################

library(data.table)
library(ranger)
library(rpart)
library(nnet)

train_models <- function(train, seed = 42){

  train <- as.data.table(train)

  if(nrow(train) < 10){

    warning("Fewer than 10 training rows - models may be unstable.")

  }

  set.seed(seed)

  models <- list()

  # Multiple Linear Regression
  models$mlr <- tryCatch(
    lm(Target ~ Predictor, data = train),
    error = function(e) NULL
  )

  # Random Forest
  models$rf <- tryCatch(
    ranger(Target ~ Predictor, data = train, num.trees = 500),
    error = function(e) NULL
  )

  # Decision Tree
  models$dt <- tryCatch(
    rpart(Target ~ Predictor, data = train, method = "anova"),
    error = function(e) NULL
  )

  # Artificial Neural Network (single hidden layer, regression)
  models$ann <- tryCatch(
    nnet(
      Target ~ Predictor,
      data    = train,
      size    = 5,
      linout  = TRUE,
      trace   = FALSE,
      maxit   = 500
    ),
    error = function(e) NULL
  )

  return(models)

}

predict_model <- function(model, model_type, newdata){

  if(is.null(model)){

    return(rep(NA_real_, nrow(newdata)))

  }

  preds <- switch(
    model_type,
    mlr = predict(model, newdata = newdata),
    rf  = predict(model, data = newdata)$predictions,
    dt  = predict(model, newdata = newdata),
    ann = as.numeric(predict(model, newdata = newdata))
  )

  return(as.numeric(preds))

}
