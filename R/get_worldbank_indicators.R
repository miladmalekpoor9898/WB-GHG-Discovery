############################################################
# Function: get_worldbank_indicators
#
# Purpose:
# Download metadata of all World Bank indicators
#
# Author: Milad Malekpoor
############################################################
library(httr2)
library(jsonlite)
library(dplyr)

get_worldbank_indicators <- function(per_page = 1000){
  
  message("Downloading indicator metadata...")
  
  url <- paste0(
    "https://api.worldbank.org/v2/indicator?",
    "format=json",
    "&page=1",
    "&per_page=",per_page
  )
  
  response <-
    request(url) |>
    req_perform()
  
  json <-
    response |>
    resp_body_string() |>
    fromJSON(flatten = TRUE)
  
  total_pages <- json[[1]]$pages
  
  indicators <- json[[2]]
  
  if(total_pages>1){
    
    for(i in 2:total_pages){
      
      message("Page ",i," of ",total_pages)
      
      url <- paste0(
        "https://api.worldbank.org/v2/indicator?",
        "format=json",
        "&page=",i,
        "&per_page=",per_page
      )
      
      response <-
        request(url) |>
        req_perform()
      
      json <-
        response |>
        resp_body_string() |>
        fromJSON(flatten = TRUE)
      
      indicators <-
        bind_rows(
          indicators,
          json[[2]]
        )
      
    }
    
  }
  
  indicators
  
}
source("R/download_indicator_data.R")

gdp <-
  download_indicator_data(
    "NY.GDP.MKTP.CD"
  )

head(gdp)