#############################################################
#
# File:
# 02_detect_leakage.R
#
# Stage:
# 2.2 - Target Leakage Detection
#
# Purpose:
# Automatically detect and remove indicators that directly
# or indirectly encode GHG emission information (target,
# direct, derived, or component leakage) using the
# dictionary-driven pattern list from Stage 2.1's output.
#
# Inputs:
# candidates  - data.table from Stage 2.1
#               (output/gate2/gate2_candidates.csv)
# dictionary  - data.table from load_leakage_dictionary()
# target_code - indicator code of the GHG target, forced
#               out regardless of dictionary matches
#
# Outputs:
# output/gate2/removed_emission_indicators.csv
# output/gate2/leakage_summary.csv
# output/gate2/gate2_candidates.csv (overwritten, leak-free)
#
# Returned object:
# list(candidates = <leak-free data.table>,
#      removed    = <removed data.table>,
#      summary    = <counts by Category/MatchedPattern>)
#
# Algorithm:
# 1. Build a lower-cased search string per indicator
#    (Indicator Name + Indicator Code)
# 2. For every active dictionary pattern, flag indicators
#    whose search string matches (regex, case-insensitive)
# 3. First match wins (category/pattern/confidence recorded)
# 4. Force-flag the target variable itself as leakage
# 5. Split into candidates (Leakage == FALSE) vs removed
#
# Complexity:
# O(n * p) where n = indicators, p = active dictionary
# patterns
#
# Future improvements:
# Move from single fixed-string/regex matching to a
# weighted multi-pattern confidence score, so partial
# matches on multiple weak patterns can still trigger
# removal.
#
#############################################################

library(data.table)
library(stringr)

detect_target_leakage <- function(
    candidates,
    dictionary,
    target_code = "EN.GHG.ALL.MT.CE.AR5",
    target_name = "Total greenhouse gas emissions including LULUCF (Mt CO2e)"
){

  dt <- copy(as.data.table(candidates))

  dt[, SearchText := tolower(paste(`Indicator Name`, `Indicator Code`))]

  dt[, Leakage        := FALSE]
  dt[, MatchedPattern := NA_character_]
  dt[, Category       := NA_character_]
  dt[, Confidence     := NA_real_]

  for(i in seq_len(nrow(dictionary))){

    pattern <- dictionary$Pattern[i]

    idx <- str_detect(dt$SearchText, regex(pattern, ignore_case = TRUE))

    idx <- idx & !dt$Leakage

    if(any(idx)){

      dt[idx, `:=`(
        Leakage        = TRUE,
        MatchedPattern = pattern,
        Category       = dictionary$Category[i],
        Confidence     = dictionary$Confidence[i]
      )]

    }

  }

  #----------------------------------------
  # Force-remove the target variable itself
  #----------------------------------------

  is_target <- dt$`Indicator Code` == target_code |
    tolower(dt$`Indicator Name`) == tolower(target_name)

  if(any(is_target)){

    dt[is_target, `:=`(
      Leakage        = TRUE,
      MatchedPattern = "TARGET_VARIABLE",
      Category       = "Target",
      Confidence     = 1
    )]

  }

  dt[, SearchText := NULL]

  return(dt)

}

export_leakage_results <- function(results){

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  candidates <- results[Leakage == FALSE]
  removed    <- results[Leakage == TRUE]

  summary <- removed[, .N, by = .(Category, MatchedPattern)][order(-N)]

  fwrite(candidates, "output/gate2/gate2_candidates.csv")
  fwrite(removed,    "output/gate2/removed_emission_indicators.csv")
  fwrite(summary,    "output/gate2/leakage_summary.csv")

  cat("\n=========================================\n")
  cat("GIAF v2.0 - Gate 2 - Stage 2.2\n")
  cat("Target Leakage Detection\n")
  cat("=========================================\n")
  cat("Input Indicators :", nrow(results), "\n")
  cat("Removed          :", nrow(removed), "\n")
  cat("Remaining        :", nrow(candidates), "\n")
  cat(
    "Removal Rate     :",
    round(100 * nrow(removed) / nrow(results), 2), "%\n"
  )
  cat("=========================================\n")

  invisible(
    list(candidates = candidates, removed = removed, summary = summary)
  )

}
