# ============================================================
# GIAF v2.0
# Export Input for Gate 2
# ============================================================

library(data.table)

export_gate2_input <- function(
    
  gate1_file = "output/gate1_results.csv",
  
  output_file = "output/gate2_input.csv"
  
){
  
  cat("\nLoading Gate1 results...\n")
  
  gate1 <- fread(gate1_file)
  
  required_columns <- c(
    
    "Indicator Code",
    
    "Indicator Name",
    
    "DQS",
    
    "Status"
    
  )
  
  missing_columns <- setdiff(
    
    required_columns,
    
    names(gate1)
    
  )
  
  if(length(missing_columns)>0){
    
    stop(
      
      paste(
        
        "Missing columns:",
        
        paste(
          
          missing_columns,
          
          collapse=", "
          
        )
        
      )
      
    )
    
  }
  
  gate2_input <-
    
    gate1[
      
      Status=="PASS",
      
      ..required_columns
      
    ]
  
  setorder(
    
    gate2_input,
    
    -DQS
    
  )
  
  fwrite(
    
    gate2_input,
    
    output_file
    
  )
  
  cat("\n")
  
  cat("-----------------------------\n")
  
  cat("Gate2 Input Export\n")
  
  cat("-----------------------------\n")
  
  cat(
    
    "Indicators:",
    
    nrow(gate2_input),
    
    "\n"
    
  )
  
  cat(
    
    "Saved to:",
    
    output_file,
    
    "\n"
    
  )
  
  cat("-----------------------------\n")
  
  invisible(gate2_input)
  
}
source("R/gate2/export_gate2_input.R")

gate2_input <- export_gate2_input()

