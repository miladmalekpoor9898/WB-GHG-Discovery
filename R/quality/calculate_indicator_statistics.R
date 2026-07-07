library(data.table)

calculate_indicator_statistics <- function(
    data,
    start_year = 2000,
    end_year = 2023
){
  
  dt <- as.data.table(copy(data))
  
  year_cols <- intersect(
    as.character(start_year:end_year),
    names(dt)
  )
  
  if(length(year_cols) == 0){
    stop("No year columns found.")
  }
  
  # فقط ستون‌های سال
  long <- melt(
    dt,
    id.vars = c(
      "Country Name",
      "Country Code",
      "Indicator Name",
      "Indicator Code"
    ),
    measure.vars = year_cols,
    variable.name = "Year",
    value.name = "Value",
    variable.factor = FALSE
  )
  
  long[, Value := as.numeric(Value)]
  
  stats <- long[
    ,
    .(
      Countries = uniqueN(`Country Code`),
      Years = uniqueN(Year[!is.na(Value)]),
      
      MissingRate = mean(is.na(Value)),
      
      Mean = mean(Value, na.rm = TRUE),
      Median = median(Value, na.rm = TRUE),
      
      SD = sd(Value, na.rm = TRUE),
      
      Variance = var(Value, na.rm = TRUE),
      
      Minimum = min(Value, na.rm = TRUE),
      
      Maximum = max(Value, na.rm = TRUE),
      
      ZeroRatio = mean(Value == 0, na.rm = TRUE)
    ),
    by = .(
      `Indicator Code`,
      `Indicator Name`
    )
  ]
  
  # Coefficient of Variation
  stats[
    ,
    CV := fifelse(
      abs(Mean) < 1e-12,
      NA_real_,
      SD / abs(Mean)
    )
  ]
  
  stats[]
  
}
source("R/quality/calculate_indicator_statistics.R")
statistics <- calculate_indicator_statistics(
  wdi,
  start_year = 2000,
  end_year = 2023
)
dim(statistics)

head(statistics)

summary(statistics)
length(unique(wdi$`Indicator Code`))
length(unique(statistics$`Indicator Code`))
