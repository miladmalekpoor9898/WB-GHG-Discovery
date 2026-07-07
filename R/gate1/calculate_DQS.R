#############################################################
#
# File:
# calculate_DQS.R
#
# Purpose:
# Calculate Data Quality Score
#
#############################################################

library(data.table)

calculate_DQS <- function(statistics){
  
  dt <- copy(as.data.table(statistics))
  
  dt[
    
    ,
    
    DQS := round(
      
      0.25*MissingScore+
        
        0.20*CountryScore+
        
        0.15*TemporalScore+
        
        0.20*ContinuityScore+
        
        0.20*InformationScore,
      
      2
      
    )
    
  ]
  
  dt[
    
    ,
    
    Status:=fcase(
      
      DQS>=80,"PASS",
      
      DQS>=60,"REVIEW",
      
      default="FAIL"
      
    )
    
  ]
  
  return(dt)
  
}
