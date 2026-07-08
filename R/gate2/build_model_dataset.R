#############################################################
#
# File:
# build_model_dataset.R
#
#
# Stage:
# 2.3 - Dataset Builder
#
# Purpose:
# Build one modelling dataset per candidate indicator by
# joining Country + Year + Target + Predictor from the
# long-format World Bank dataset. No multivariate models -
# one predictor per dataset, one indicator per model.
#
# Inputs:
# data           - raw long-format WDI data.table
# target         - data.table from load_target_variable()
# indicator_code - single candidate indicator code
#
# Outputs:
# none (in-memory only; build_all_model_datasets writes a
# manifest to output/gate2/dataset_manifest.csv)
#
# Returned object:
# build_model_dataset()      -> single data.table with
#   `Country Code`, `Country Name`, Year, Predictor, Target
# build_all_model_datasets() -> named list of the above,
#   one entry per candidate indicator code
#
# Algorithm:
# Inner-join predictor values to target values by
# Country Code / Country Name / Year, then drop incomplete
# rows so no missing target values remain.
#
# Complexity:
# O(n) per indicator; O(n * k) overall for k candidate
# indicators
#
# Future improvements:
# Vectorise across indicators with a single wide-to-long
# reshape + split() instead of k independent merges, once
# k grows large enough for this to matter.
#
#############################################################

library(data.table)

build_model_dataset <- function(
    data,
    target,
    indicator_code
){

  predictor <- copy(as.data.table(data))[`Indicator Code` == indicator_code]

  if(nrow(predictor) == 0){

    warning(paste("No rows found for indicator:", indicator_code))

    return(data.table(
      `Country Code` = character(),
      `Country Name` = character(),
      Year           = integer(),
      Predictor      = double(),
      Target         = double()
    ))

  }

  predictor <- predictor[, .(
    `Country Code`,
    `Country Name`,
    Year,
    Predictor = Value
  )]

  dataset <- merge(
    predictor,
    target,
    by = c("Country Code", "Country Name", "Year")
  )

  # No missing target values allowed
  dataset <- dataset[!is.na(Target)]

  dataset <- dataset[complete.cases(dataset)]

  return(dataset)

}

#----------------------------------------------------------
# Build a dataset for every candidate indicator.
#
# Designed to be trivially parallelisable: each indicator is
# processed independently with no shared mutable state, so
# the inner call can be swapped for future_lapply()/
# furrr::future_map() without any changes to the body.
#----------------------------------------------------------

build_all_model_datasets <- function(
    data,
    candidates,
    target_code = "EN.GHG.ALL.MT.CE.AR5"
){

  target <- load_target_variable(data, target_code)

  indicators <- candidates$`Indicator Code`

  cat("\nBuilding modelling datasets for", length(indicators), "indicators...\n")

  pb <- txtProgressBar(min = 0, max = length(indicators), style = 3)

  datasets <- vector("list", length(indicators))
  names(datasets) <- indicators

  for(i in seq_along(indicators)){

    datasets[[i]] <- build_model_dataset(data, target, indicators[i])

    setTxtProgressBar(pb, i)

  }

  close(pb)

  n_obs <- vapply(datasets, nrow, integer(1))

  manifest <- data.table(
    `Indicator Code` = indicators,
    Observations     = n_obs
  )

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  fwrite(manifest, "output/gate2/dataset_manifest.csv")

  cat(
    "Built", sum(n_obs > 0), "non-empty datasets out of",
    length(indicators), "candidates.\n"
  )

  return(datasets)

}
