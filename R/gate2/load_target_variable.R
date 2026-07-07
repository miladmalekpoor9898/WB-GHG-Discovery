# ============================================================
# Load Target Variable
# ============================================================

library(data.table)

load_target_variable <- function(data){
  
  target_code <- "EN.GHG.ALL.LULU.MT.CE.AR5"
  
  target <- copy(data)[
    `Indicator Code` == target_code
  ]
  
  if(nrow(target)==0){
    
    stop("Target variable not found.")
    
  }
  
  target <- target[
    ,
    .(
      
      `Country Code`,
      `Country Name`,
      Year,
      Target = Value
      
    )
    
  ]
  
  target
  
}
