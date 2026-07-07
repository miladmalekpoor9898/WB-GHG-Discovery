#=========================================================
# File: calculate_temporal_score.R
#
# Purpose:
# Calculate Temporal Coverage Score
#
# Author: Milad Malekpoor
# Project: GHG-Discovery
#=========================================================

library(data.table)

calculate_temporal_score <- function(
    statistics,
    total_years = 24
){
  
  dt <- copy(as.data.table(statistics))
  
  dt[
    ,
    TemporalScore := round(
      (Years / total_years) * 100,
      2
    )
  ]
  
  return(dt)
  
}

