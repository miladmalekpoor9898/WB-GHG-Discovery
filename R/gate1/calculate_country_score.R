#=========================================================
# File: calculate_country_score.R
# Purpose:
# Calculate Country Coverage Score
#=========================================================

library(data.table)

calculate_country_score <- function(statistics){
  
  dt <- copy(as.data.table(statistics))
  
  max_country <- max(dt$Countries, na.rm = TRUE)
  
  dt[
    ,
    CountryScore := round(
      Countries / max_country * 100,
      2
    )
  ]
  
  return(dt)
  
}
