#############################################################
#
# File:
# load_target_variable.R
#
# Purpose:
# Extract the fixed GHG target variable from the raw
# long-format World Bank dataset.
#
# Inputs:
# data        - raw long-format WDI data.table with columns
#               `Country Code`, `Country Name`, `Indicator
#               Code`, Year, Value
# target_code - World Bank indicator code of the target
#
# Outputs:
# none (in-memory only)
#
# Returned object:
# data.table with columns `Country Code`, `Country Name`,
# Year, Target
#
# Algorithm:
# Filter raw data to the target indicator code, rename
# Value -> Target.
#
# Complexity:
# O(n) in raw data rows
#
# Future improvements:
# Support multiple simultaneous targets (CO2, CH4, N2O,
# total GHG) by returning a named list rather than a single
# data.table.
#
#############################################################

library(data.table)

load_target_variable <- function(
    data,
    target_code = "EN.GHG.ALL.MT.CE.AR5"
){

  target <- copy(as.data.table(data))[`Indicator Code` == target_code]

  if(nrow(target) == 0){

    stop(paste("Target variable not found:", target_code))

  }

  target <- target[, .(
    `Country Code`,
    `Country Name`,
    Year,
    Target = Value
  )]

  return(target)

}
