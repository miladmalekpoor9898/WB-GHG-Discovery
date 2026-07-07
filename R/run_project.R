#############################################################
#
# GHG-Discovery
#
# Main Runner
#
#############################################################

rm(list = ls())

cat("\014")

options(stringsAsFactors = FALSE)

#############################################################
# Load Packages
#############################################################

required_packages <- c(
  
  "data.table",
  
  "dplyr",
  
  "arrow",
  
  "readr"
  
)

installed <- rownames(installed.packages())

for(pkg in required_packages){
  
  if(!(pkg %in% installed)){
    
    install.packages(pkg)
    
  }
  
  suppressPackageStartupMessages(
    
    library(
      
      pkg,
      
      character.only = TRUE
      
    )
    
  )
  
}

#############################################################
# Load Framework
#############################################################

source("R/load_project.R")

load_project()

#############################################################
# Load Data
#############################################################

cat("---------------------------------\n")
cat("Loading World Bank Dataset\n")
cat("---------------------------------\n")

wdi <- load_wdi_data()

cat("Rows :",nrow(wdi),"\n")

cat("Indicators :",
    
    length(unique(
      
      wdi$`Indicator Code`
      
    )),"\n\n")

#############################################################
# Run Gate 1
#############################################################

cat("---------------------------------\n")
cat("Running Gate 1\n")
cat("---------------------------------\n")

gate1_results <- run_gate1(
  
  data = wdi,
  
  start_year = 2000,
  
  end_year = 2023
  
)

#############################################################
# Save Outputs
#############################################################

dir.create(
  
  "output",
  
  showWarnings = FALSE
  
)

write.csv(
  
  gate1_results,
  
  "output/gate1_results.csv",
  
  row.names = FALSE
  
)

#############################################################
# Summary
#############################################################

cat("\n")

cat("---------------------------------\n")

cat("Project Finished\n")

cat("---------------------------------\n")

cat("Indicators :",nrow(gate1_results),"\n")

cat(
  
  "Mean DQS :",
  
  round(
    
    mean(
      
      gate1_results$DQS,
      
      na.rm=TRUE
      
    ),
    
    2
    
  ),
  
  "\n"
  
)

cat("\n")

cat("Top 10 Indicators\n\n")

print(
  
  gate1_results[
    
    order(-gate1_results$DQS),
    
  ][1:10,]
  
)

cat("\nDone.\n")
