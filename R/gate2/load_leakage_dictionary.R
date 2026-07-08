#############################################################
#
# File:
# load_leakage_dictionary.R
#
# Purpose:
# Load the dictionary-driven pattern list used for target
# leakage detection (Stage 2.2). Keeping the dictionary in
# data/metadata/leakage_dictionary.csv means new leakage
# patterns can be added without touching any R code.
#
# Inputs:
# dictionary_file - path to the leakage dictionary CSV.
#                    Required columns: Pattern, Category,
#                    Confidence, Active
#
# Outputs:
# none (in-memory only)
#
# Returned object:
# data.table of active leakage patterns, lower-cased
#
# Algorithm:
# Read CSV, drop inactive rows, normalise pattern casing.
#
# Complexity:
# O(n) in dictionary rows
#
# Future improvements:
# Support regex validation at load time so malformed
# patterns fail fast instead of silently matching nothing.
#
#############################################################

library(data.table)

load_leakage_dictionary <- function(
    dictionary_file = "data/metadata/leakage_dictionary.csv"
){

  if(!file.exists(dictionary_file)){

    stop(paste("Leakage dictionary not found:", dictionary_file))

  }

  dictionary <- fread(dictionary_file)

  required_columns <- c("Pattern", "Category", "Confidence", "Active")

  missing_columns <- setdiff(required_columns, names(dictionary))

  if(length(missing_columns) > 0){

    stop(
      paste(
        "Leakage dictionary is missing required columns:",
        paste(missing_columns, collapse = ", ")
      )
    )

  }

  dictionary <- dictionary[Active == TRUE]

  if(nrow(dictionary) == 0){

    stop("Leakage dictionary contains no active patterns.")

  }

  dictionary[, Pattern := tolower(Pattern)]

  return(dictionary)

}
