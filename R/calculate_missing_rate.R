calculate_missing_rate <- function(data){
  
  if(is.null(data))
    return(1)
  
  mean(is.na(data$value))
  
}
source("R/calculate_missing_rate.R")

calculate_missing_rate(gdp)
