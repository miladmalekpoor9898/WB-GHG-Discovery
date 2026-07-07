source("R/get_worldbank_indicators.R")
source("R/download_indicator_data.R")
source("R/calculate_missing_rate.R")

indicators <- get_worldbank_indicators()

results <- data.frame()

for(i in 1:20){
  
  id <- indicators$id[i]
  
  cat(i,id,"\n")
  
  data <- download_indicator_data(id)
  
  missing <- calculate_missing_rate(data)
  
  results <-
    
    rbind(
      
      results,
      
      data.frame(
        
        indicator=id,
        
        missing_rate=missing
        
      )
      
    )
  
}

results
