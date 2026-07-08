#############################################################
#
# File:
# 07_split_train_test.R
#
# Stage:
# 2.7 - Train / Validation / Test Split
#
# Purpose:
# Split a single-indicator dataset by year into training,
# validation, and test sets. Time is never shuffled.
#
# Inputs:
# dataset      - single indicator dataset with a Year column
# train_years  - integer vector/range (default 2000:2018)
# val_years    - integer vector/range (default 2019:2021)
# test_years   - integer vector/range (default 2022:2023)
#
# Outputs:
# none (in-memory only)
#
# Returned object:
# list(train = ..., validation = ..., test = ...)
#
# Algorithm:
# Simple boolean filter by Year membership in each range.
#
# Complexity:
# O(n)
#
# Future improvements:
# Make the split boundaries configurable per-run via the
# Gate 2 pipeline config rather than hard defaults, so
# future data vintages don't require code edits.
#
#############################################################

library(data.table)

split_train_test <- function(
    dataset,
    train_years = 2000:2018,
    val_years   = 2019:2021,
    test_years  = 2022:2023
){

  dt <- as.data.table(dataset)

  split <- list(
    train      = dt[Year %in% train_years],
    validation = dt[Year %in% val_years],
    test       = dt[Year %in% test_years]
  )

  return(split)

}
