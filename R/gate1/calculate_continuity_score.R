#=========================================================
# File: calculate_continuity_score.R
#
# Purpose:
# Calculate Continuity Score for each indicator
#
# Continuity =
# Longest consecutive non-missing observations
#
# Output:
# ContinuityScore (0-100)
#
#=========================================================

library(data.table)

calculate_continuity_score <- function(
    data,
    start_year = 2000,
    end_year = 2023
){
  
  dt <- as.data.table(copy(data))
  
  years <- as.character(start_year:end_year)
  
  # فقط ستون‌های موردنیاز
  dt <- dt[
    ,
    c(
      "Country Code",
      "Indicator Code",
      years
    ),
    with = FALSE
  ]
  
  #---------------------------------------------------
  # تابع پیدا کردن طولانی‌ترین بازه پیوسته
  #---------------------------------------------------
  
  longest_run <- function(x){
    
    x <- !is.na(x)
    
    if(all(!x))
      return(0)
    
    r <- rle(x)
    
    max(r$lengths[r$values])
    
  }
  
  #---------------------------------------------------
  
  dt[
    ,
    LongestRun := apply(
      .SD,
      1,
      longest_run
    ),
    .SDcols = years
  ]
  
  continuity <- dt[
    ,
    .(
      MeanLongestRun = mean(LongestRun),
      
      MedianLongestRun = median(LongestRun),
      
      ContinuityScore =
        round(
          mean(LongestRun) /
            length(years) *
            100,
          2
        )
    ),
    by = "Indicator Code"
  ]
  
  return(continuity)
  
}
