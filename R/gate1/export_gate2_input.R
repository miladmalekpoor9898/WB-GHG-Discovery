# ============================================================
# GIAF v2.0
# Export Gate2 Input
# ============================================================

library(data.table)

export_gate2_input <- function(gate1_results,
                               output_dir = "output") {
  
  dt <- as.data.table(gate1_results)
  
  required_cols <- c(
    "Indicator Code",
    "Indicator Name",
    "DQS",
    "Status"
  )
  
  missing_cols <- setdiff(required_cols, names(dt))
  
  if (length(missing_cols) > 0) {
    stop(
      paste(
        "Missing columns:",
        paste(missing_cols, collapse = ", ")
      )
    )
  }
  
  gate2_input <- dt[
    Status == "PASS",
    ..required_cols
  ]
  
  setorder(gate2_input, -DQS)
  
  fwrite(
    gate2_input,
    file.path(output_dir, "gate2_input.csv")
  )
  
  cat("\n---------------------------------\n")
  cat("Gate2 Input Export\n")
  cat("---------------------------------\n")
  cat("Indicators exported :", nrow(gate2_input), "\n")
  cat("Output :", file.path(output_dir, "gate2_input.csv"), "\n")
  cat("---------------------------------\n")
  
  invisible(gate2_input)
}
