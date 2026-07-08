#############################################################
#
# File:
# 01_load_gate2_candidates.R
#
# Stage:
# 2.1 - Load & Validate Candidates
#
# Purpose:
# Load the indicators that passed Gate 1 (Data Quality
# Assessment), validate the input structure, confirm the
# GHG target variable is present in the raw dataset, and
# write a project log for reproducibility.
#
# Inputs:
# gate1_file   - path to output/gate1_results.csv (or a
#                data.table already in memory)
# raw_data     - full long-format WDI data.table, used only
#                to confirm the target variable exists
# target_code  - World Bank indicator code of the target
#
# Outputs:
# output/gate2/gate2_candidates.csv
# output/gate2/gate2_log.txt
#
# Returned object:
# data.table of PASS-status candidate indicators
#
# Algorithm:
# 1. Read/validate the Gate 1 export
# 2. Keep only Status == "PASS"
# 3. Confirm target_code exists in raw_data
# 4. Persist candidates + a text log
#
# Complexity:
# O(n) in the number of Gate 1 indicators
#
# Future improvements:
# Replace the flat log file with a structured run manifest
# (e.g. jsonlite) once the reporting stage stabilises.
#
#############################################################

library(data.table)

load_gate2_candidates <- function(
    gate1_file  = "output/gate1_results.csv",
    raw_data    = NULL,
    target_code = "EN.GHG.ALL.MT.CE.AR5"
){

  required_columns <- c(
    "Indicator Code",
    "Indicator Name",
    "DQS",
    "Status"
  )

  #----------------------------------------
  # Load input
  #----------------------------------------

  if(is.data.frame(gate1_file)){

    gate1 <- as.data.table(gate1_file)

  } else {

    if(!file.exists(gate1_file)){

      stop(paste("Gate1 export not found:", gate1_file))

    }

    gate1 <- fread(gate1_file)

  }

  missing_columns <- setdiff(required_columns, names(gate1))

  if(length(missing_columns) > 0){

    stop(
      paste(
        "Gate1 export is missing required columns:",
        paste(missing_columns, collapse = ", ")
      )
    )

  }

  #----------------------------------------
  # Filter PASS-only candidates
  #----------------------------------------

  candidates <- gate1[Status == "PASS", ..required_columns]

  setorder(candidates, -DQS)

  if(nrow(candidates) == 0){

    stop("No indicators with Status == 'PASS' were found in Gate1 output.")

  }

  #----------------------------------------
  # Verify target variable exists
  #----------------------------------------

  target_in_raw <- TRUE

  if(!is.null(raw_data)){

    target_in_raw <- target_code %in% raw_data$`Indicator Code`

    if(!target_in_raw){

      stop(
        paste(
          "Target variable", target_code,
          "was not found in the raw dataset."
        )
      )

    }

  }

  #----------------------------------------
  # Persist outputs
  #----------------------------------------

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  fwrite(candidates, "output/gate2/gate2_candidates.csv")

  log_lines <- c(
    "=========================================",
    "GIAF v2.0 - Gate 2 - Stage 2.1",
    "Load & Validate Candidates",
    "=========================================",
    paste("Timestamp        :", Sys.time()),
    paste("Gate1 indicators :", nrow(gate1)),
    paste("PASS candidates  :", nrow(candidates)),
    paste("Target code      :", target_code),
    paste("Target verified  :", target_in_raw),
    "========================================="
  )

  writeLines(log_lines, "output/gate2/gate2_log.txt")

  cat(paste(log_lines, collapse = "\n"), "\n")

  return(candidates)

}
