# ============================================================
# Gate2
# Phase2
# Dataset Preparation
# ============================================================

library(data.table)

gate2_phase2 <- function(data){
  
  candidates <-
    
    fread(
      
      "output/gate2/gate2_candidates.csv"
      
    )
  
  target <-
    
    load_target_variable(data)
  
  datasets <- list()
  
  indicators <-
    
    candidates$
    
    `Indicator Code`
  
  pb <-
    
    txtProgressBar(
      
      min=0,
      
      max=length(indicators),
      
      style=3
      
    )
  
  for(i in seq_along(indicators)){
    
    datasets[[ indicators[i] ]] <-
      
      build_model_dataset(
        
        data,
        
        target,
        
        indicators[i]
        
      )
    
    setTxtProgressBar(pb,i)
    
  }
  
  close(pb)
  
  datasets
  
}
source("R/gate2/load_target_variable.R")

source("R/gate2/build_model_dataset.R")

source("R/gate2/gate2_phase2.R")
datasets <- gate2_phase2(data)
str(data)
class(data)
names(data)
dim(data)