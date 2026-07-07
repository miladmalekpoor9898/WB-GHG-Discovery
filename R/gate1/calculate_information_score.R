#############################################################
#
# File:
# calculate_information_score.R
#
# Purpose:
# Calculate Information Score (0-100)
#
#############################################################

library(data.table)

calculate_information_score <- function(data,
                                        start_year = 2000,
                                        end_year = 2023){
  
  dt <- copy(as.data.table(data))
  
  years <- as.character(start_year:end_year)
  
  long <- melt(
    dt,
    id.vars = c("Indicator Code"),
    measure.vars = years,
    variable.name = "Year",
    value.name = "Value"
  )
  
  info <- long[
    ,
    {
      
      values <- Value[!is.na(Value)]
      
      if(length(values)==0){
        
        list(
          
          CV = NA_real_,
          
          ZeroRatio = NA_real_,
          
          ConstantRatio = 1,
          
          UniqueRatio = 0,
          
          InformationScore = 0
          
        )
        
      }else{
        
        cv <- sd(values)/abs(mean(values))
        
        if(is.nan(cv)|is.infinite(cv)) cv <- 0
        
        zero_ratio <- mean(values==0)
        
        unique_ratio <- length(unique(values))/length(values)
        
        constant_ratio <- 1-unique_ratio
        
        cv_score <- pmin(cv,2)/2*100
        
        zero_score <- (1-zero_ratio)*100
        
        constant_score <- (1-constant_ratio)*100
        
        unique_score <- unique_ratio*100
        
        information <-
          
          0.40*cv_score+
          
          0.20*zero_score+
          
          0.20*constant_score+
          
          0.20*unique_score
        
        list(
          
          CV=cv,
          
          ZeroRatio=zero_ratio,
          
          ConstantRatio=constant_ratio,
          
          UniqueRatio=unique_ratio,
          
          InformationScore=round(information,2)
          
        )
        
      }
      
    },
    
    by="Indicator Code"
    
  ]
  
  return(info)
  
}
