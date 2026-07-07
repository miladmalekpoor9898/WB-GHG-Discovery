source("R/load_wdi_data.R")

wdi <- load_wdi_data()

dim(wdi)

names(wdi)[1:10]

head(wdi)
readLines(
  "data/raw/extracted/WDIData.csv",
  n = 10
)
