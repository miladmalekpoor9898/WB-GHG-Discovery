#############################################################
#
# File:
# 06_scale_features.R
#
# Stage:
# 2.6 - Feature Scaling
#
# Purpose:
# Optionally scale the Predictor column. Scaling parameters
# are always fit on the training split ONLY and then applied
# to validation/test, to avoid leaking test-set statistics
# into the transform (must be called after Stage 2.7).
#
# Inputs:
# train / newdata - data.tables with a Predictor column
# method          - "none" (default), "standard",
#                    "minmax", "robust"
#
# Outputs:
# none (in-memory only)
#
# Returned object:
# fit_scaler()   -> list(method, params) - fitted on train
# apply_scaler() -> data.table with Predictor rescaled
#                    using the fitted params
#
# Algorithm:
# standard - (x - mean) / sd
# minmax   - (x - min) / (max - min)
# robust   - (x - median) / IQR
#
# Complexity:
# O(n) to fit, O(n) to apply
#
# Future improvements:
# Extend to scale engineered/derived features once Gate 2
# moves beyond single-predictor models.
#
#############################################################

library(data.table)

fit_scaler <- function(
    train,
    method = c("none", "standard", "minmax", "robust")
){

  method <- match.arg(method)

  x <- train$Predictor

  params <- switch(
    method,
    none     = list(),
    standard = list(mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE)),
    minmax   = list(min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE)),
    robust   = list(
      median = median(x, na.rm = TRUE),
      iqr    = IQR(x, na.rm = TRUE)
    )
  )

  return(list(method = method, params = params))

}

apply_scaler <- function(newdata, scaler){

  dt <- copy(as.data.table(newdata))

  if(scaler$method == "none"){

    return(dt)

  }

  p <- scaler$params

  if(scaler$method == "standard"){

    denom <- ifelse(p$sd == 0, 1, p$sd)

    dt[, Predictor := (Predictor - p$mean) / denom]

  } else if(scaler$method == "minmax"){

    denom <- ifelse((p$max - p$min) == 0, 1, p$max - p$min)

    dt[, Predictor := (Predictor - p$min) / denom]

  } else if(scaler$method == "robust"){

    denom <- ifelse(p$iqr == 0, 1, p$iqr)

    dt[, Predictor := (Predictor - p$median) / denom]

  }

  return(dt)

}
