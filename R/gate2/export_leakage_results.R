# ============================================================
# GIAF v2.0
# Export Leakage Detection Results
# ============================================================

library(data.table)

export_leakage_results <- function(results){
  
  if(!dir.exists("output/gate2")){
    dir.create("output/gate2", recursive = TRUE)
  }
  
  candidates <- results[
    Leakage == FALSE
  ]
  
  removed <- results[
    Leakage == TRUE
  ]
  
  summary <- removed[
    ,
    .N,
    by = .(Category, MatchedPattern)
  ][order(-N)]
  
  fwrite(
    candidates,
    "output/gate2/gate2_candidates.csv"
  )
  
  fwrite(
    removed,
    "output/gate2/removed_emission_indicators.csv"
  )
  
  fwrite(
    summary,
    "output/gate2/leakage_summary.csv"
  )
  
  cat("\n")
  cat("=========================================\n")
  cat("Target Leakage Detection Report\n")
  cat("=========================================\n")
  
  cat("Input Indicators : ", nrow(results), "\n")
  cat("Removed          : ", nrow(removed), "\n")
  cat("Remaining        : ", nrow(candidates), "\n")
  
  cat(
    "Removal Rate    : ",
    round(100 * nrow(removed) / nrow(results), 2),
    "%\n"
  )
  
  cat("=========================================\n")
  
  invisible(candidates)
  
}
source("R/gate2/export_leakage_results.R")

gate2_candidates <- export_leakage_results(results)
###########
