#############################################################
#
# GHG-Discovery
#
# Project Manifest
#
#############################################################

project_manifest <- list(
  
  utils = c(
    
    "load_wdi_data.R"
    
  ),
  
  gate1 = c(
    
    "calculate_indicator_statistics.R",
    
    "calculate_missing_score.R",
    
    "calculate_country_score.R",
    
    "calculate_temporal_score.R",
    
    "calculate_continuity_score.R",
    
    "calculate_information_score.R",
    
    "calculate_DQS.R",
    
    "gate1_pipeline.R"
    
  ),
  
  gate2 = c(
    
  ),
  
  gate3 = c(
    
  ),
  
  visualization = c(
    
  ),
  
  dashboard = c(
    
  )
  
)
