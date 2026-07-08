#############################################################
#
# File:
# 09_generate_report.R
#
# Stage:
# 3.9 - Reporting
#
# Purpose:
# Render the final Gate 3 HTML report: summary, tier
# distribution, best indicators, timing, configuration, and
# plots.
#
# Inputs:
# ranked      - final ranked data.table from Stage 3.7
# kendalls_w  - overall concordance statistic from Stage 3.3
# config      - named list of run settings (pillar weights,
#               tier thresholds, robustness weights)
# timing      - character string describing total runtime
#
# Outputs:
# output/gate3/Gate3_Report.html
#
# Returned object:
# invisible(path to the rendered report)
#
# Algorithm:
# Render R/gate3/templates/gate3_report.Rmd with
# rmarkdown::render(), passing all Gate 3 artefacts in as
# knitr params, mirroring Gate 2's Stage 2.14 design so the
# report stays a pure presentation layer.
#
# Complexity:
# O(n) in the size of the tables being rendered
#
# Future improvements:
# Add a combined Gate 1 -> Gate 2 -> Gate 3 "full pipeline"
# report once all three gates are routinely run together.
#
# Additional dependency:
# Requires the `rmarkdown` package and a working pandoc
# installation, same as Gate 2's Stage 2.14.
#
#############################################################

generate_gate3_report <- function(
    ranked,
    kendalls_w,
    config = list(),
    timing = "unknown",
    template = "R/gate3/templates/gate3_report.Rmd",
    output_file = "Gate3_Report.html",
    output_dir  = "output/gate3"
){

  if(!requireNamespace("rmarkdown", quietly = TRUE)){

    stop(
      "The 'rmarkdown' package is required for Stage 3.9. ",
      "Install it with install.packages('rmarkdown')."
    )

  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  rmarkdown::render(
    input       = template,
    output_file = output_file,
    output_dir  = output_dir,
    knit_root_dir = normalizePath("."),
    params = list(
      ranked     = ranked,
      kendalls_w = kendalls_w,
      config     = config,
      timing     = timing
    ),
    envir = new.env(),
    quiet = TRUE
  )

  report_path <- file.path(output_dir, output_file)

  cat("\nStage 3.9 - Report rendered to", report_path, "\n")

  invisible(report_path)

}
