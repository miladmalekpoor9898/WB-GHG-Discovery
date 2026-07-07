#############################################################
#
# File:
# gate1_pipeline.R
#
# Purpose:
# Execute Gate 1
#
#############################################################

library(data.table)
library(arrow)

run_gate1 <- function(data,
                      start_year=2000,
                      end_year=2023){
  
  cat("Calculating statistics...\n")
  
  statistics <-
    
    calculate_indicator_statistics(
      
      data,
      
      start_year,
      
      end_year
      
    )
  
  cat("Missing Score...\n")
  
  statistics <-
    
    calculate_missing_score(
      
      statistics
      
    )
  
  cat("Country Score...\n")
  
  statistics <-
    
    calculate_country_score(
      
      statistics
      
    )
  
  cat("Temporal Score...\n")
  
  statistics <-
    
    calculate_temporal_score(
      
      statistics,
      
      total_years=end_year-start_year+1
      
    )
  
  cat("Continuity Score...\n")
  
  continuity <-
    
    calculate_continuity_score(
      
      data,
      
      start_year,
      
      end_year
      
    )
  
  statistics <-
    
    merge(
      
      statistics,
      
      continuity,
      
      by="Indicator Code",
      
      all.x=TRUE
      
    )
  
  cat("Information Score...\n")
  
  information <-
    
    calculate_information_score(
      
      data,
      
      start_year,
      
      end_year
      
    )
  
  statistics <-
    
    merge(
      
      statistics,
      
      information,
      
      by="Indicator Code",
      
      all.x=TRUE
      
    )
  
  cat("Calculating DQS...\n")
  
  statistics <-
    
    calculate_DQS(
      
      statistics
      
    )
  
  dir.create(
    
    "data/processed",
    
    recursive=TRUE,
    
    showWarnings=FALSE
    
  )
  
  dir.create(
    
    "output",
    
    recursive=TRUE,
    
    showWarnings=FALSE
    
  )
  
  write_parquet(
    
    statistics,
    
    "data/processed/gate1_results.parquet"
    
  )
  
  fwrite(
    
    statistics,
    
    "output/gate1_results.csv"
    
  )
  
  fwrite(
    
    statistics[order(-DQS)][1:50],
    
    "output/top50_indicators.csv"
    
  )
  
  cat("Gate 1 Completed Successfully.\n")
  
  return(statistics)
  
}
source("R/gate1/export_gate2_input.R")

export_gate2_input(gate1_results)
