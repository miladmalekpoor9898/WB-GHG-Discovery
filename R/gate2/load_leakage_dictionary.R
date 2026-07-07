# ============================================================
# GIAF v2.0
# Load Leakage Dictionary
# ============================================================

library(data.table)

load_leakage_dictionary <- function(
    
  dictionary_file =
    "data/metadata/leakage_dictionary.csv"
  
){
  
  dictionary <- fread(dictionary_file)
  
  dictionary <- dictionary[
    Active == TRUE
  ]
  
  dictionary[
    ,
    Pattern := tolower(Pattern)
  ]
  
  return(dictionary)
  
}
source("R/gate2/load_leakage_dictionary.R")

dictionary <- load_leakage_dictionary()

dictionary
