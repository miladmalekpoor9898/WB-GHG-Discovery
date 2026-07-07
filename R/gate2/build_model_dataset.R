# ============================================================
# Build Dataset for One Indicator
# ============================================================

library(data.table)

build_model_dataset <- function(
    data,
    target,
    indicator_code
){
  
  predictor <- copy(data)[
    
    `Indicator Code` == indicator_code
    
  ]
  
  predictor <- predictor[
    ,
    .(
      
      `Country Code`,
      `Country Name`,
      Year,
      Predictor = Value
      
    )
    
  ]
  
  dataset <- merge(
    
    predictor,
    target,
    
    by=c(
      
      "Country Code",
      "Country Name",
      "Year"
      
    )
    
  )
  
  dataset <- dataset[
    complete.cases(dataset)
  ]
  
  dataset
  
}
