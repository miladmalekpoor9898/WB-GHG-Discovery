library(data.table)

screen_indicators_wide <- function(
    data,
    start_year = 2000,
    end_year = 2023,
    missing_threshold = 0.50,
    min_countries = 100,
    min_years = 10
){
  
  dt <- as.data.table(copy(data))
  
  year_cols <- intersect(
    as.character(start_year:end_year),
    names(dt)
  )
  
  # تعداد سال‌های دارای داده در هر ردیف
  dt[, observations := rowSums(!is.na(.SD)),
     .SDcols = year_cols]
  
  # تعداد سال‌های گمشده
  dt[, missing_rate := 1 - observations / length(year_cols)]
  
  summary <- dt[,
                .(
                  countries = .N,
                  observations = sum(observations),
                  avg_missing = mean(missing_rate)
                ),
                by = .(
                  `Indicator Code`,
                  `Indicator Name`
                )
  ]
  
  summary[, keep :=
            avg_missing <= missing_threshold &
            countries >= min_countries &
            observations >= countries * min_years]
  
  filtered <- dt[
    summary[keep == TRUE],
    on = .(
      `Indicator Code`,
      `Indicator Name`
    )
  ]
  
  list(
    summary = summary,
    filtered = filtered
  )
  
}
source("R/load_wdi_data.R")
source("R/screen_indicators_wide.R")

wdi <- load_wdi_data(
  "data/raw/extracted/WDIData.csv"
)

screen <- screen_indicators_wide(
  wdi,
  start_year = 2000,
  end_year = 2023,
  missing_threshold = 0.50,
  min_countries = 100,
  min_years = 10
)
table(screen$summary$keep)
