#############################################################
#
# File:
# gate3_pipeline.R
#
# Purpose:
# Execute Gate 3 (Robustness & Consensus Engine) end to end,
# stage by stage, on top of Gate 2's model performance and
# IPS outputs. Gate 3 trains nothing new - it is pure
# aggregation over Gate 2's existing per-model results.
#
# Inputs:
# performance_file / ips_file / candidates_file - Gate 2
#   exports (see 01_load_gate3_input.R for defaults)
# weight_rank / weight_score - Stage 3.5 Robustness Score
#   weighting (default 0.5 / 0.5)
# weight_dqs / weight_ips / weight_rs - Stage 3.6 Consensus
#   Engine weighting (default 0.40 / 0.35 / 0.25,
#   quality-heavy)
#
# Outputs:
# All intermediate CSVs described in each stage file, plus
# output/gate3/Gate3_Report.html
#
# Returned object:
# list(rank_matrix, rank_consistency, score_consistency,
#      robustness, gds, ranked)
#
# Algorithm:
# Runs Stages 3.1 -> 3.9 in order: load Gate 2 outputs ->
# build per-algorithm rank matrix -> rank consistency
# (Kendall's W) -> score consistency (cross-model CV) ->
# Robustness Score -> Consensus Engine (GDS + tiers) ->
# final ranking -> visualization -> report.
#
# Complexity:
# O(n log n), dominated by the ranking/sorting steps -
# Gate 3 is lightweight compared to Gate 2 since no model
# training happens here.
#
# Future improvements:
# Chain directly onto an in-memory run_gate2() result
# (skip the CSV round-trip) once Gate 2 and Gate 3 are
# routinely run back-to-back in the same session.
#
#############################################################

library(data.table)

source("R/gate3/01_load_gate3_input.R")
source("R/gate3/02_build_rank_matrix.R")
source("R/gate3/03_rank_consistency.R")
source("R/gate3/04_score_consistency.R")
source("R/gate3/05_calculate_robustness.R")
source("R/gate3/06_consensus_engine.R")
source("R/gate3/07_rank_final.R")
source("R/gate3/08_visualize_gate3.R")
source("R/gate3/09_generate_report.R")

run_gate3 <- function(
    performance_file = "output/gate2/model_performance.csv",
    ips_file          = "output/gate2/ips_scores.csv",
    candidates_file    = "output/gate2/gate2_candidates.csv",
    weight_rank  = 0.5,
    weight_score = 0.5,
    weight_dqs   = 0.40,
    weight_ips   = 0.35,
    weight_rs    = 0.25,
    render_report = TRUE
){

  t0 <- Sys.time()

  # Stage 3.1
  gate3_input <- load_gate3_input(performance_file, ips_file, candidates_file)

  # Stage 3.2
  rank_matrix <- build_rank_matrix(gate3_input$performance)

  # Stage 3.3
  rank_consistency <- calculate_rank_consistency(rank_matrix)

  # Stage 3.4
  score_consistency <- calculate_score_consistency(rank_matrix)

  # Stage 3.5
  robustness <- calculate_robustness(
    rank_consistency$per_indicator,
    score_consistency,
    weight_rank  = weight_rank,
    weight_score = weight_score
  )

  # Stage 3.6
  gds <- calculate_consensus(
    gate3_input$meta,
    robustness,
    weight_dqs = weight_dqs,
    weight_ips = weight_ips,
    weight_rs  = weight_rs
  )

  # Stage 3.7
  ranked <- rank_final_indicators(gds)

  # Stage 3.8
  plots <- generate_gate3_plots(ranked)

  t1 <- Sys.time()

  timing <- paste(round(as.numeric(difftime(t1, t0, units = "secs")), 1), "seconds")

  # Stage 3.9
  if(render_report){

    generate_gate3_report(
      ranked     = ranked,
      kendalls_w = rank_consistency$kendalls_w,
      config = list(
        weight_rank  = weight_rank,
        weight_score = weight_score,
        weight_dqs   = weight_dqs,
        weight_ips   = weight_ips,
        weight_rs    = weight_rs,
        tiers        = "A>=90, B>=80, C>=70, D>=60, E>=50, F<50"
      ),
      timing = timing
    )

  }

  cat("\n=========================================\n")
  cat("Gate 3 Completed Successfully in", timing, "\n")
  cat("=========================================\n")

  return(list(
    rank_matrix        = rank_matrix,
    rank_consistency    = rank_consistency,
    score_consistency  = score_consistency,
    robustness          = robustness,
    gds                = gds,
    ranked              = ranked
  ))

}
source("R/gate3/gate3_pipeline.R")

results <- run_gate3()   # defaults read straight from output/gate2/*.csv
