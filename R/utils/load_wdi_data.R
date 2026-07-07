library(arrow)

load_wdi_data <- function(){
  
  file <- "data/processed/WDI_filtered.parquet"
  
  if(!file.exists(file)){
    
    stop("WDI_filtered.parquet not found.")
    
  }
  
  data <- read_parquet(file)
  
  return(data)
  
}
