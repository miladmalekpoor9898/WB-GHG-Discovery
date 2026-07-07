library(arrow)

source("R/gate2/leakage_dictionary.R")

source("R/gate2/01_detect_target_leakage.R")

gate2_phase1 <- function(){
  
  gate1 <-
    read_parquet(
      "output/gate1/gate1_results.parquet"
    )
  
  gate2_candidates <-
    detect_target_leakage(
      gate1
    )
  
  return(gate2_candidates)
  
}
source("R/gate2/gate2_pipeline.R")

gate2_candidates <- gate2_phase1()
list.files("output", recursive = TRUE)
