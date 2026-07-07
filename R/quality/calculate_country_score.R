library(data.table)

calculate_country_score <- function(summary_dt){
  
  max_country <- max(summary_dt$countries)
  
  summary_dt[
    ,
    CountryScore :=
      round(
        countries /
          max_country *
          100,
        2
      )
  ]
  
  summary_dt
  
}
