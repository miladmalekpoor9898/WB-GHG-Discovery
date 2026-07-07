library(vroom)

load_wdi_data <- function(path = "data/raw/extracted/WDIData.csv"){
  
  message("Loading WDI database...")
  
  vroom::vroom(
    file = path,
    delim = ",",
    show_col_types = FALSE
  )
  
}
