library(httr2)
library(jsonlite)
library(dplyr)

download_indicator_data <- function(indicator){
  
  url <- paste0(
    
    "https://api.worldbank.org/v2/country/all/indicator/",
    indicator,
    "?format=json&per_page=20000"
    
  )
  
  response <-
    request(url) |>
    req_perform()
  
  json <-
    response |>
    resp_body_string() |>
    fromJSON(flatten = TRUE)
  
  data <- json[[2]]
  
  if(is.null(data))
    return(NULL)
  
  data
}

