#############################################################
#
# GHG-Discovery Framework Loader
#
#############################################################

load_project <- function(root = "R",
                         verbose = TRUE){
  
  source(file.path(root,"manifest.R"))
  
  if(verbose){
    
    cat("\n")
    cat("=========================================\n")
    cat("Loading GHG-Discovery Framework\n")
    cat("=========================================\n\n")
    
  }
  
  for(module in names(project_manifest)){
    
    files <- project_manifest[[module]]
    
    if(length(files)==0) next
    
    if(verbose){
      
      cat("Module :",module,"\n")
      
    }
    
    for(f in files){
      
      path <- file.path(root,module,f)
      
      if(!file.exists(path)){
        
        warning(path," not found.")
        
        next
        
      }
      
      tryCatch(
        
        {
          
          source(path)
          
        },
        
        error=function(e){
          
          stop(
            
            paste(
              
              "Error while loading",
              
              path,
              
              "\n",
              
              e$message
              
            )
            
          )
          
        }
        
      )
      
      if(verbose){
        
        cat("   Loaded :",f,"\n")
        
      }
      
    }
    
    if(verbose){
      
      cat("\n")
      
    }
    
  }
  
  if(verbose){
    
    cat("Framework Loaded Successfully.\n\n")
    
  }
  
}
