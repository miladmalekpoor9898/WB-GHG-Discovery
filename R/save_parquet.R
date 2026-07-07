install.packages("arrow")
library(arrow)

save_parquet_database <- function(screen){
  
  dir.create(
    "data/processed",
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  write_parquet(
    screen$filtered,
    "data/processed/WDI_filtered.parquet",
    compression = "zstd"
  )
  
  write_parquet(
    screen$summary,
    "data/processed/indicator_summary.parquet",
    compression = "zstd"
  )
  
  message("Parquet files saved successfully.")
  
}
