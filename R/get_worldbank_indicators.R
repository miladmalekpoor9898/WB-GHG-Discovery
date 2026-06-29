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

get_worldbank_indicators <- function(page = 1, per_page = 1000) {
  
  url <- paste0(
    "https://api.worldbank.org/v2/indicator?",
    "format=json",
    "&page=", page,
    "&per_page=", per_page
  )
  
  response <- request(url) |>
    req_perform()
  
  json <- response |>
    resp_body_string() |>
    fromJSON(flatten = TRUE)
  
  indicators <- json[[2]]
  
  return(indicators)
}
