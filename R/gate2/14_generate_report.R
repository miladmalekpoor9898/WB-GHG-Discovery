#############################################################
#
# File:
# 14_generate_report.R
#
# Stage:
# 2.14 - Reporting
#
# Purpose:
# Render the final Gate 2 HTML report: summary, removed
# indicators, model statistics, best indicators, timing,
# configuration, and plots.
#
# Inputs:
# candidates, removed, performance, ranked - outputs from
#   earlier Gate 2 stages
# config  - named list of run settings (imputation strategy,
#           scaling method, CV settings, etc.)
# timing  - character string describing total runtime
#
# Outputs:
# output/gate2/Gate2_Report.html
#
# Returned object:
# invisible(path to the rendered report)
#
# Algorithm:
# Render R/gate2/templates/gate2_report.Rmd with
# rmarkdown::render(), passing all Gate 2 artefacts in as
# knitr params so the report stays a pure presentation
# layer with no analysis logic of its own.
#
# Complexity:
# O(n) in the size of the tables being rendered
#
# Future improvements:
# Parameterise the theme/branding and add a PDF output
# format once the report needs to go into a manuscript
# appendix.
#
# Additional dependency:
# This stage requires the `rmarkdown` package (and a
# working pandoc installation), which sits outside the
# framework's core dependency list (data.table/arrow/
# future.apply/ranger/rpart/nnet/ggplot2) because reporting
# is the one stage that genuinely needs document rendering.
#
#############################################################

generate_gate2_report <- function(
    candidates,
    removed,
    performance,
    ranked,
    config = list(),
    timing = "unknown",
    template = "R/gate2/templates/gate2_report.Rmd",
    output_file = "Gate2_Report.html",
    output_dir  = "output/gate2"
){

  if(!requireNamespace("rmarkdown", quietly = TRUE)){

    stop(
      "The 'rmarkdown' package is required for Stage 2.14. ",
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
      candidates  = candidates,
      removed     = removed,
      performance = performance,
      ranked      = ranked,
      config      = config,
      timing      = timing
    ),
    envir = new.env(),
    quiet = TRUE
  )

  report_path <- file.path(output_dir, output_file)

  cat("\nStage 2.14 - Report rendered to", report_path, "\n")

  invisible(report_path)

}
