library(arrow)

load_filtered_database <- function(){
  
  read_parquet(
    "data/processed/WDI_filtered.parquet"
  )
  
}

load_indicator_summary <- function(){
  
  read_parquet(
    "data/processed/indicator_summary.parquet"
  )
  
}
source("R/save_parquet.R")

save_parquet_database(screen)
source("R/load_parquet.R")

wdi <- load_filtered_database()

summary <- load_indicator_summary()

dim(wdi)

dim(summary)

head(summary)
