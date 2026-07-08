#############################################################
#
# File:
# 04_clean_dataset.R
#
# Stage:
# 2.4 - Data Cleaning
#
# Purpose:
# Remove duplicate rows, impossible values, sparse
# countries, and indicators below the minimum sample size,
# reporting everything that gets dropped along the way.
#
# Inputs:
# dataset          - single indicator dataset from Stage 2.3
#                     (`Country Code`, `Country Name`, Year,
#                     Predictor, Target)
# min_country_obs  - minimum observations required per
#                     country to be retained (default 5)
# min_total_obs    - minimum total observations required for
#                     the indicator to be retained (default
#                     30)
#
# Outputs:
# none (in-memory only; clean_all_datasets writes a report
# to output/gate2/cleaning_report.csv)
#
# Returned object:
# clean_model_dataset() -> list(data = <cleaned data.table>,
#   removed = <named integer vector of rows removed by
#   reason>)
# clean_all_datasets()  -> named list of cleaned datasets
#   (indicators failing min_total_obs are dropped entirely)
#
# Algorithm:
# 1. Drop exact duplicate rows
# 2. Drop non-finite / impossible values (NA, NaN, Inf,
#    and negative emissions values, since GHG emissions and
#    most WDI indicators cannot be physically negative
#    unless the indicator is explicitly a rate of change)
# 3. Drop countries with fewer than min_country_obs rows
# 4. Drop the whole indicator if it falls below
#    min_total_obs after steps 1-3
#
# Complexity:
# O(n log n) per indicator, dominated by duplicate detection
#
# Future improvements:
# Make the "impossible value" rule indicator-aware (some
# WDI indicators, e.g. GDP growth, are legitimately
# negative) via a metadata flag instead of a blanket rule
# on Target only.
#
#############################################################

library(data.table)

clean_model_dataset <- function(
    dataset,
    min_country_obs = 5,
    min_total_obs    = 30
){

  dt <- copy(as.data.table(dataset))

  n_start <- nrow(dt)

  removed <- c(
    duplicates       = 0L,
    non_finite       = 0L,
    negative_target  = 0L,
    sparse_countries = 0L
  )

  #----------------------------------------
  # Duplicates
  #----------------------------------------

  is_dup <- duplicated(dt)

  removed["duplicates"] <- sum(is_dup)

  dt <- dt[!is_dup]

  #----------------------------------------
  # Impossible / non-finite values
  #----------------------------------------

  is_finite <- is.finite(dt$Predictor) & is.finite(dt$Target)

  removed["non_finite"] <- sum(!is_finite)

  dt <- dt[is_finite]

  is_negative_target <- dt$Target < 0

  removed["negative_target"] <- sum(is_negative_target)

  dt <- dt[!is_negative_target]

  #----------------------------------------
  # Sparse countries
  #----------------------------------------

  country_counts <- dt[, .N, by = `Country Code`]

  keep_countries <- country_counts[N >= min_country_obs, `Country Code`]

  removed["sparse_countries"] <- nrow(dt) - nrow(dt[`Country Code` %in% keep_countries])

  dt <- dt[`Country Code` %in% keep_countries]

  attr(dt, "n_start") <- n_start
  attr(dt, "n_end")   <- nrow(dt)
  attr(dt, "passes_min_total_obs") <- nrow(dt) >= min_total_obs

  return(list(data = dt, removed = removed))

}

#----------------------------------------------------------
# Clean every dataset produced in Stage 2.3. Independent per
# indicator, safe for future_lapply()/furrr::future_map().
#----------------------------------------------------------

clean_all_datasets <- function(
    datasets,
    min_country_obs = 5,
    min_total_obs    = 30
){

  indicators <- names(datasets)

  report <- vector("list", length(indicators))

  cleaned <- vector("list", length(indicators))
  names(cleaned) <- indicators

  keep <- logical(length(indicators))

  for(i in seq_along(indicators)){

    result <- clean_model_dataset(
      datasets[[i]],
      min_country_obs = min_country_obs,
      min_total_obs    = min_total_obs
    )

    keep[i] <- attr(result$data, "passes_min_total_obs")

    if(keep[i]){

      cleaned[[i]] <- result$data

    }

    report[[i]] <- data.table(
      `Indicator Code`  = indicators[i],
      n_start           = attr(result$data, "n_start"),
      n_end             = attr(result$data, "n_end"),
      duplicates        = unname(result$removed["duplicates"]),
      non_finite        = unname(result$removed["non_finite"]),
      negative_target   = unname(result$removed["negative_target"]),
      sparse_countries  = unname(result$removed["sparse_countries"]),
      retained          = keep[i]
    )

  }

  cleaning_report <- rbindlist(report)

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  fwrite(cleaning_report, "output/gate2/cleaning_report.csv")

  cat("\n=========================================\n")
  cat("Stage 2.4 - Data Cleaning\n")
  cat("=========================================\n")
  cat("Indicators in  :", length(indicators), "\n")
  cat("Indicators out :", sum(keep), "\n")
  cat("Dropped (below min_total_obs) :", sum(!keep), "\n")
  cat("=========================================\n")

  return(cleaned[keep])

}
