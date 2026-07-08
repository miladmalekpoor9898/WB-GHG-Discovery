#############################################################
#
# File:
# 05_impute_missing_values.R
#
# Stage:
# 2.5 - Missing Value Imputation
#
# Purpose:
# Provide several interchangeable strategies for imputing
# missing Predictor values within a single-indicator
# dataset (Target is never imputed - Stage 2.3/2.4 already
# guarantee no missing target values).
#
# Inputs:
# dataset  - single indicator dataset (Country Code,
#            Country Name, Year, Predictor, Target)
# strategy - one of "complete_case", "linear", "locf",
#            "country_mean", "median", "knn"
# k        - neighbours to use when strategy == "knn"
#
# Outputs:
# none (in-memory only; impute_all_datasets writes a report
# to output/gate2/imputation_report.csv)
#
# Returned object:
# impute_missing_values() -> imputed data.table
# impute_all_datasets()   -> named list of imputed datasets
#
# Algorithm:
# complete_case - drop rows with missing Predictor
# linear        - stats::approx() per country, ordered by
#                 Year, linear interpolation (no
#                 extrapolation beyond observed range)
# locf          - last-observation-carried-forward per
#                 country, ordered by Year
# country_mean  - fill with the per-country mean Predictor
# median        - fill with the global median Predictor
# knn           - nearest-neighbour imputation in
#                 (Year, Target) space; falls back to
#                 median with a warning if the `RANN`
#                 package is unavailable, since KNN was
#                 marked optional in the spec and RANN is
#                 outside the framework's core dependency
#                 list (data.table/arrow/future.apply/
#                 ranger/rpart/nnet/ggplot2)
#
# Complexity:
# O(n log n) per indicator for the ordered strategies,
# O(n) for mean/median
#
# Future improvements:
# Promote KNN to a first-class strategy once a lightweight
# nearest-neighbour dependency is approved for the project.
#
#############################################################

library(data.table)

impute_missing_values <- function(
    dataset,
    strategy = c(
      "complete_case", "linear", "locf",
      "country_mean", "median", "knn"
    ),
    k = 5
){

  strategy <- match.arg(strategy)

  dt <- copy(as.data.table(dataset))

  n_missing <- sum(is.na(dt$Predictor))

  if(n_missing == 0 || strategy == "complete_case"){

    dt <- dt[!is.na(Predictor)]

    return(dt)

  }

  setorder(dt, `Country Code`, Year)

  if(strategy == "linear"){

    dt[
      ,
      Predictor := {

        if(sum(!is.na(Predictor)) >= 2){

          approx(
            x    = Year,
            y    = Predictor,
            xout = Year,
            rule = 1
          )$y

        } else {

          Predictor

        }

      },
      by = `Country Code`
    ]

  } else if(strategy == "locf"){

    dt[
      ,
      Predictor := {

        filled <- Predictor

        last_val <- NA_real_

        for(j in seq_along(filled)){

          if(!is.na(filled[j])){

            last_val <- filled[j]

          } else if(!is.na(last_val)){

            filled[j] <- last_val

          }

        }

        filled

      },
      by = `Country Code`
    ]

  } else if(strategy == "country_mean"){

    dt[
      ,
      Predictor := fifelse(
        is.na(Predictor),
        mean(Predictor, na.rm = TRUE),
        Predictor
      ),
      by = `Country Code`
    ]

  } else if(strategy == "median"){

    global_median <- median(dt$Predictor, na.rm = TRUE)

    dt[is.na(Predictor), Predictor := global_median]

  } else if(strategy == "knn"){

    if(requireNamespace("RANN", quietly = TRUE)){

      complete_idx <- which(!is.na(dt$Predictor))
      missing_idx  <- which(is.na(dt$Predictor))

      if(length(complete_idx) >= k && length(missing_idx) > 0){

        nn <- RANN::nn2(
          data  = dt[complete_idx, .(Year, Target)],
          query = dt[missing_idx, .(Year, Target)],
          k     = k
        )

        neighbour_means <- apply(
          nn$nn.idx, 1,
          function(idx) mean(dt$Predictor[complete_idx[idx]])
        )

        dt[missing_idx, Predictor := neighbour_means]

      }

    } else {

      warning("RANN not available - falling back to median imputation for 'knn'.")

      global_median <- median(dt$Predictor, na.rm = TRUE)

      dt[is.na(Predictor), Predictor := global_median]

    }

  }

  # Any residual NA (e.g. countries with a single observation
  # under linear/LOCF) is dropped rather than left in the model
  dt <- dt[!is.na(Predictor)]

  return(dt)

}

#----------------------------------------------------------
# Impute every dataset produced in Stage 2.4. Independent per
# indicator, safe for future_lapply()/furrr::future_map().
#----------------------------------------------------------

impute_all_datasets <- function(
    datasets,
    strategy = "linear",
    k = 5
){

  indicators <- names(datasets)

  report <- vector("list", length(indicators))

  imputed <- vector("list", length(indicators))
  names(imputed) <- indicators

  for(i in seq_along(indicators)){

    before <- sum(is.na(datasets[[i]]$Predictor))

    imputed[[i]] <- impute_missing_values(
      datasets[[i]],
      strategy = strategy,
      k = k
    )

    after <- sum(is.na(imputed[[i]]$Predictor))

    report[[i]] <- data.table(
      `Indicator Code` = indicators[i],
      strategy         = strategy,
      n_missing_before = before,
      n_missing_after  = after,
      n_rows_final     = nrow(imputed[[i]])
    )

  }

  imputation_report <- rbindlist(report)

  dir.create("output/gate2", recursive = TRUE, showWarnings = FALSE)

  fwrite(imputation_report, "output/gate2/imputation_report.csv")

  cat("\nStage 2.5 - Imputation ('", strategy, "') complete for ",
      length(indicators), " indicators.\n", sep = "")

  return(imputed)

}
