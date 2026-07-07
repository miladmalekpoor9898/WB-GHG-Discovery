#=========================================================
# File: calculate_missing_score.R
# Purpose:
# Calculate Missing Score for each indicator
#=========================================================

library(data.table)

calculate_missing_score <- function(statistics){
  
  dt <- copy(as.data.table(statistics))
  
  dt[
    ,
    MissingScore := round(
      (1 - MissingRate) * 100,
      2
    )
  ]
  
  return(dt)
  
}
