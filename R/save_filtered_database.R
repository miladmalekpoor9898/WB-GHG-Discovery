library(data.table)

save_filtered_database <- function(screen){
  
  dir.create(
    "data/processed",
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  fwrite(
    screen$filtered,
    "data/processed/WDI_filtered.csv"
  )
  
  fwrite(
    screen$summary,
    "output/indicator_summary.csv"
  )
  
}
source("R/save_filtered_database.R")

save_filtered_database(screen)
