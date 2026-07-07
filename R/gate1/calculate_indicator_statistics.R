#=========================================================
# File:
# calculate_indicator_statistics.R
#
# Purpose:
# Calculate descriptive statistics for each
# World Bank indicator
#=========================================================

library(data.table)

calculate_indicator_statistics <- function(
    data,
    start_year = 2000,
    end_year = 2023
){
  
  dt <- as.data.table(copy(data))
  
  years <- as.character(start_year:end_year)
  
  dt <- dt[
    ,
    c(
      "Country Code",
      "Indicator Code",
      "Indicator Name",
      years
    ),
    with = FALSE
  ]
  
  long <- melt(
    dt,
    id.vars = c(
      "Country Code",
      "Indicator Code",
      "Indicator Name"
    ),
    variable.name = "Year",
    value.name = "Value"
  )
  
  statistics <-
    
    long[
      ,
      .(
        
        Countries =
          uniqueN(`Country Code`),
        
        Years =
          uniqueN(Year),
        
        MissingRate =
          mean(is.na(Value)),
        
        Mean =
          mean(Value, na.rm = TRUE),
        
        Median =
          median(Value, na.rm = TRUE),
        
        SD =
          sd(Value, na.rm = TRUE),
        
        Variance =
          var(Value, na.rm = TRUE),
        
        Minimum =
          suppressWarnings(
            min(Value, na.rm = TRUE)
          ),
        
        Maximum =
          suppressWarnings(
            max(Value, na.rm = TRUE)
          ),
        
        ZeroRatio =
          mean(Value == 0, na.rm = TRUE),
        
        CV =
          sd(Value, na.rm = TRUE) /
          abs(mean(Value, na.rm = TRUE))
        
      ),
      
      by = .(
        `Indicator Code`,
        `Indicator Name`
      )
      
    ]
  
  statistics[
    is.nan(CV),
    CV := NA_real_
  ]
  
  statistics[
    is.infinite(CV),
    CV := NA_real_
  ]
  
  return(statistics)
  
}
