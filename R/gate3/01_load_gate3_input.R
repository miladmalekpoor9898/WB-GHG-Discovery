#############################################################
#
# File:
# 01_load_gate3_input.R
#
# Stage:
# 3.1 - Load & Validate Gate 2 Outputs
#
# Purpose:
# Load Gate 2's model performance table, IPS scores, and
# candidate metadata (DQS), validate their structure, and
# join them into a single working table for the Robustness
# & Consensus Engine. Gate 3 never retrains any models - it
# is pure aggregation over Gate 2's existing outputs.
#
# Inputs:
# performance_file - output/gate2/model_performance.csv
#                     (Indicator Code, model_type, split, n,
#                     RMSE, MAE, R2, MAPE, AdjR2)
# ips_file          - output/gate2/ips_scores.csv
#                     (Indicator Code, Accuracy, Stability,
#                     Generalization, CVPerformance, IPS)
# candidates_file    - output/gate2/gate2_candidates.csv
#                     (Indicator Code, Indicator Name, DQS)
#
# Outputs:
# output/gate3/gate3_input.csv
# output/gate3/gate3_log.txt
#
# Returned object:
# list(performance = <data.table>, ips = <data.table>,
#      meta = <data.table with Indicator Code, Indicator
#      Name, DQS, IPS>)
#
# Algorithm:
# 1. Read and validate the three Gate 2 exports
# 2. Left-join DQS + IPS onto the candidate indicator list
# 3. Log row counts and any indicators missing IPS (i.e.
#    Gate 2 dropped them before scoring) for transparency
#
# Complexity:
# O(n) in the number of Gate 2 candidates
#
# Future improvements:
# Accept in-memory data.tables directly (as Gate 2's Stage
# 2.1 does) so Gate 3 can be chained onto a live Gate 2 run
# without round-tripping through disk.
#
#############################################################

library(data.table)

load_gate3_input <- function(
    performance_file = "output/gate2/model_performance.csv",
    ips_file          = "output/gate2/ips_scores.csv",
    candidates_file    = "output/gate2/gate2_candidates.csv"
){

  for(f in c(performance_file, ips_file, candidates_file)){

    if(!file.exists(f)) stop(paste("Required Gate 2 output not found:", f))

  }

  performance <- fread(performance_file)
  ips         <- fread(ips_file)
  candidates  <- fread(candidates_file)

  required_perf <- c("Indicator Code", "model_type", "split", "R2")
  missing_perf  <- setdiff(required_perf, names(performance))

  if(length(missing_perf) > 0){

    stop(
      paste(
        "model_performance.csv is missing required columns:",
        paste(missing_perf, collapse = ", ")
      )
    )

  }

  required_ips <- c("Indicator Code", "IPS")
  missing_ips  <- setdiff(required_ips, names(ips))

  if(length(missing_ips) > 0){

    stop(
      paste(
        "ips_scores.csv is missing required columns:",
        paste(missing_ips, collapse = ", ")
      )
    )

  }

  required_meta <- c("Indicator Code", "Indicator Name", "DQS")
  missing_meta  <- setdiff(required_meta, names(candidates))

  if(length(missing_meta) > 0){

    stop(
      paste(
        "gate2_candidates.csv is missing required columns:",
        paste(missing_meta, collapse = ", ")
      )
    )

  }

  meta <- merge(
    candidates[, .(`Indicator Code`, `Indicator Name`, DQS)],
    ips[, .(`Indicator Code`, IPS)],
    by = "Indicator Code",
    all.x = TRUE
  )

  n_missing_ips <- sum(is.na(meta$IPS))

  #----------------------------------------
  # Persist outputs
  #----------------------------------------

  dir.create("output/gate3", recursive = TRUE, showWarnings = FALSE)

  gate3_input <- merge(
    meta,
    performance[split == "test", .(`Indicator Code`, model_type, R2)],
    by = "Indicator Code",
    all.x = TRUE
  )

  fwrite(gate3_input, "output/gate3/gate3_input.csv")

  log_lines <- c(
    "=========================================",
    "GIAF v2.0 - Gate 3 - Stage 3.1",
    "Load & Validate Gate 2 Outputs",
    "=========================================",
    paste("Timestamp                 :", Sys.time()),
    paste("Candidate indicators      :", nrow(meta)),
    paste("Indicators missing IPS    :", n_missing_ips),
    paste("Performance rows (test)   :", nrow(performance[split == "test"])),
    "========================================="
  )

  writeLines(log_lines, "output/gate3/gate3_log.txt")

  cat(paste(log_lines, collapse = "\n"), "\n")

  return(list(performance = performance, ips = ips, meta = meta))

}
