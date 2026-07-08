#############################################################
#
# File:
# gate2_pipeline.R
#
# Purpose:
# Execute Gate 2 (Predictive Assessment Engine) end to end,
# stage by stage, on top of Gate 1's PASS-status candidates.
#
# Inputs:
# data          - raw long-format WDI data.table (Country
#                 Code, Country Name, Indicator Code,
#                 Indicator Name, Year, Value)
# gate1_file    - path to Gate 1's CSV export, or a
#                 data.table already in memory
# target_code   - GHG target indicator code
# impute_strategy / scale_method / min_country_obs /
# min_total_obs / train_years / val_years / test_years /
# cv_initial_years / cv_horizon / cv_step - see the
# individual stage files for details
#
# Outputs:
# All intermediate CSVs described in each stage file, plus
# output/gate2/Gate2_Report.html
#
# Returned object:
# list(candidates, removed, performance, cv_results, ranked)
#
# Algorithm:
# Runs Stages 2.1 -> 2.14 in order, exactly as specified:
# load & validate -> leakage detection -> dataset build ->
# clean -> impute -> (scale is applied inside the per-
# indicator worker, after the split) -> split -> train ->
# cross-validate -> evaluate -> IPS -> rank -> visualize ->
# report.
#
# Every indicator is processed independently in
# run_gate2_indicator() with no shared mutable state, so
# that function is designed to be swapped from a plain
# lapply() to future.apply::future_lapply() /
# furrr::future_map() for parallel execution without any
# other code changes.
#
# Complexity:
# O(k * (model_training_cost + cv_cost)) for k candidate
# indicators
#
# Future improvements:
# Swap the sequential lapply() calls below for
# future.apply::future_lapply() once the framework's
# parallel backend is configured (see "Parallel Design" in
# the Gate 2 specification).
#
#############################################################

library(data.table)
library(arrow)

source("R/gate2/01_load_gate2_candidates.R")
source("R/gate2/load_leakage_dictionary.R")
source("R/gate2/02_detect_leakage.R")
source("R/gate2/load_target_variable.R")
source("R/gate2/build_model_dataset.R")
source("R/gate2/04_clean_dataset.R")
source("R/gate2/05_impute_missing_values.R")
source("R/gate2/06_scale_features.R")
source("R/gate2/07_split_train_test.R")
source("R/gate2/08_train_models.R")
source("R/gate2/09_cross_validate.R")
source("R/gate2/10_evaluate_models.R")
source("R/gate2/11_calculate_ips.R")
source("R/gate2/12_rank_indicators.R")
source("R/gate2/13_visualize_results.R")
source("R/gate2/14_generate_report.R")

#----------------------------------------------------------
# Per-indicator worker: clean -> impute -> split -> scale ->
# train -> CV. Pure function of its inputs, no shared state,
# safe to parallelise.
#----------------------------------------------------------

run_gate2_indicator <- function(
    dataset,
    impute_strategy  = "linear",
    scale_method     = "none",
    min_country_obs  = 5,
    min_total_obs    = 30,
    train_years      = 2000:2018,
    val_years        = 2019:2021,
    test_years       = 2022:2023,
    cv_initial_years = 10,
    cv_horizon       = 2,
    cv_step          = 2,
    seed             = 42
){

  cleaned <- clean_model_dataset(dataset, min_country_obs, min_total_obs)

  if(!attr(cleaned$data, "passes_min_total_obs")){

    return(NULL)

  }

  imputed <- impute_missing_values(cleaned$data, strategy = impute_strategy)

  if(nrow(imputed) < min_total_obs){

    return(NULL)

  }

  split <- split_train_test(imputed, train_years, val_years, test_years)

  if(nrow(split$train) < 10 || nrow(split$test) < 2){

    return(NULL)

  }

  scaler <- fit_scaler(split$train, method = scale_method)

  split_scaled <- lapply(split, apply_scaler, scaler = scaler)

  models <- train_models(split_scaled$train, seed = seed)

  cv_results <- rolling_origin_cv(
    split_scaled$train,
    initial_years = cv_initial_years,
    horizon       = cv_horizon,
    step          = cv_step,
    seed          = seed
  )

  return(list(models = models, split = split_scaled, cv = cv_results))

}

#----------------------------------------------------------
# Full Gate 2 orchestrator
#----------------------------------------------------------

run_gate2 <- function(
    data,
    gate1_file       = "output/gate1_results.csv",
    target_code      = "EN.GHG.ALL.MT.CE.AR5",
    impute_strategy  = "linear",
    scale_method     = "none",
    min_country_obs  = 5,
    min_total_obs    = 30,
    train_years      = 2000:2018,
    val_years        = 2019:2021,
    test_years       = 2022:2023,
    cv_initial_years = 10,
    cv_horizon       = 2,
    cv_step          = 2,
    render_report    = TRUE
){

  t0 <- Sys.time()

  data <- as.data.table(data)

  # Stage 2.1
  candidates_raw <- load_gate2_candidates(gate1_file, data, target_code)

  # Stage 2.2
  dictionary <- load_leakage_dictionary()

  leakage_results <- detect_target_leakage(candidates_raw, dictionary, target_code)

  leakage_export <- export_leakage_results(leakage_results)

  candidates <- leakage_export$candidates
  removed    <- leakage_export$removed

  # Stage 2.3
  raw_datasets <- build_all_model_datasets(data, candidates, target_code)

  # Stages 2.4 - 2.9, per indicator
  cat("\nRunning Stages 2.4-2.9 per indicator...\n")

  results <- lapply(
    raw_datasets,
    run_gate2_indicator,
    impute_strategy  = impute_strategy,
    scale_method     = scale_method,
    min_country_obs  = min_country_obs,
    min_total_obs    = min_total_obs,
    train_years      = train_years,
    val_years        = val_years,
    test_years       = test_years,
    cv_initial_years = cv_initial_years,
    cv_horizon       = cv_horizon,
    cv_step          = cv_step
  )

  results <- Filter(Negate(is.null), results)

  cat("Indicators with usable models:", length(results), "\n")

  fitted_models <- lapply(results, `[[`, "models")
  splits        <- lapply(results, `[[`, "split")

  cv_results <- rbindlist(
    lapply(names(results), function(ind){
      cv <- results[[ind]]$cv
      if(nrow(cv) == 0) return(NULL)
      cv[, `Indicator Code` := ind]
      cv
    }),
    fill = TRUE
  )

  # Stage 2.10
  performance <- evaluate_all(fitted_models, splits)

  # Stage 2.11
  ips_scores <- calculate_IPS(performance, cv_results)

  # Stage 2.12
  ranked <- rank_indicators(ips_scores, candidates)

  # Stage 2.13
  plots <- generate_gate2_plots(ranked, performance)

  t1 <- Sys.time()

  timing <- paste(round(as.numeric(difftime(t1, t0, units = "mins")), 2), "minutes")

  # Stage 2.14
  if(render_report){

    generate_gate2_report(
      candidates  = candidates,
      removed     = removed,
      performance = performance,
      ranked      = ranked,
      config = list(
        target_code      = target_code,
        impute_strategy  = impute_strategy,
        scale_method     = scale_method,
        min_country_obs  = min_country_obs,
        min_total_obs    = min_total_obs,
        train_years      = paste(range(train_years), collapse = "-"),
        val_years        = paste(range(val_years), collapse = "-"),
        test_years       = paste(range(test_years), collapse = "-")
      ),
      timing = timing
    )

  }

  cat("\n=========================================\n")
  cat("Gate 2 Completed Successfully in", timing, "\n")
  cat("=========================================\n")

  return(list(
    candidates  = candidates,
    removed     = removed,
    performance = performance,
    cv_results  = cv_results,
    ranked      = ranked
  ))

}
source("R/gate2/gate2_pipeline.R")

results <- run_gate3()   # defaults read straight from output/gate2/*.csv
