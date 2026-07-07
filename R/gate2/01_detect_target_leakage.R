library(data.table)
library(stringr)
library(arrow)

detect_target_leakage <- function(gate1_results){
  
  dt <- as.data.table(gate1_results)
  
  patterns <- get_leakage_patterns()
  
  dt[
    ,
    SearchText :=
      tolower(
        paste(
          `Indicator Name`,
          `Indicator Code`
        )
      )
  ]
  
  dt[
    ,
    MatchedPattern := NA_character_
  ]
  
  for(p in patterns){
    
    idx <- str_detect(dt$SearchText,
                      fixed(
                        tolower(p)
                      ))
    
    dt[idx,
       MatchedPattern := p]
    
  }
  
  dt[
    ,
    Leakage :=
      !is.na(MatchedPattern)
  ]
  
  removed <-
    dt[
      Leakage==TRUE
    ]
  
  kept <-
    dt[
      Leakage==FALSE
    ]
  
  dir.create(
    "output/gate2",
    recursive=TRUE,
    showWarnings=FALSE
  )
  
  fwrite(
    removed,
    "output/gate2/removed_emission_indicators.csv"
  )
  
  write_parquet(
    kept,
    "output/gate2/gate2_candidates.parquet"
  )
  
  cat("\n")
  
  cat("----------------------------------\n")
  
  cat("Leakage Detection\n")
  
  cat("----------------------------------\n")
  
  cat(
    "Input Indicators :",
    nrow(dt),
    "\n"
  )
  
  cat(
    "Removed :",
    nrow(removed),
    "\n"
  )
  
  cat(
    "Remaining :",
    nrow(kept),
    "\n"
  )
  
  cat("----------------------------------\n")
  
  return(kept)
  
}
