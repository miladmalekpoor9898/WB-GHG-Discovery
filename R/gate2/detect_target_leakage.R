# ============================================================
# GIAF v2.0
# Detect Target Leakage
# ============================================================

library(data.table)
library(stringr)

detect_target_leakage <- function(
    gate2_input,
    dictionary
){
  
  dt <- copy(as.data.table(gate2_input))
  
  #----------------------------------------
  # Build search text
  #----------------------------------------
  
  dt[
    ,
    SearchText :=
      tolower(
        paste(
          `Indicator Name`,
          `Indicator Code`,
          sep = " "
        )
      )
  ]
  
  #----------------------------------------
  # Initialize
  #----------------------------------------
  
  dt[
    ,
    Leakage := FALSE
  ]
  
  dt[
    ,
    MatchedPattern := NA_character_
  ]
  
  dt[
    ,
    Category := NA_character_
  ]
  
  dt[
    ,
    Confidence := NA_real_
  ]
  
  #----------------------------------------
  # Pattern Matching
  #----------------------------------------
  
  for(i in seq_len(nrow(dictionary))){
    
    pattern <- dictionary$Pattern[i]
    
    idx <- stringr::str_detect(
      dt$SearchText,
      stringr::regex(
        pattern,
        ignore_case = TRUE
      )
    )
    
    idx <- idx &
      !dt$Leakage
    
    if(any(idx)){
      
      dt[
        idx,
        Leakage := TRUE
      ]
      
      dt[
        idx,
        MatchedPattern := pattern
      ]
      
      dt[
        idx,
        Category := dictionary$Category[i]
      ]
      
      dt[
        idx,
        Confidence := dictionary$Confidence[i]
      ]
      
    }
    
  }
  
  #----------------------------------------
  # Force remove target variable
  #----------------------------------------
  
  target_name <-
    "Total greenhouse gas emissions including LULUCF (Mt CO2e)"
  
  dt[
    tolower(`Indicator Name`) ==
      tolower(target_name),
    
    `:=`(
      
      Leakage = TRUE,
      
      MatchedPattern = "TARGET_VARIABLE",
      
      Category = "Target",
      
      Confidence = 1
      
    )
  ]
  
  return(dt)
  
}
source("R/gate2/load_leakage_dictionary.R")

source("R/gate2/detect_target_leakage.R")

dictionary <- load_leakage_dictionary()

results <- detect_target_leakage(
  
  gate2_input,
  
  dictionary
  
)
table(results$Leakage)
head(
  
  results[
    
    Leakage==TRUE,
    
    .(
      
      `Indicator Code`,
      
      `Indicator Name`,
      
      MatchedPattern,
      
      Category
      
    )
    
  ],
  
  20
)
results[
  Leakage==TRUE,
  .N,
  by=Category
]
dictionary <- load_leakage_dictionary()

results <- detect_target_leakage(
    gate2_input,
    dictionary
)

results[
    Leakage == TRUE,
    .N,
    by = Category
]
dictionary <- load_leakage_dictionary()

results <- detect_target_leakage(
  gate2_input,
  dictionary
)

results[
  Leakage == TRUE,
  .N,
  by = Category
]