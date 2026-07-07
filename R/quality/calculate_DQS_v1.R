library(data.table)

calculate_DQS_v1 <- function(statistics){
  
  dt <- as.data.table(copy(statistics))
  
  max_country <- max(dt$Countries, na.rm = TRUE)
  max_year <- max(dt$Years, na.rm = TRUE)
  
  dt[, MissingScore := (1 - MissingRate) * 100]
  
  dt[, CountryScore := Countries / max_country * 100]
  
  dt[, TemporalScore := Years / max_year * 100]
  
  dt[, ZeroScore := (1 - ZeroRatio) * 100]
  
  dt[
    ,
    DQS :=
      round(
        0.40 * MissingScore +
          0.20 * CountryScore +
          0.20 * TemporalScore +
          0.20 * ZeroScore,
        2
      )
  ]
  
  setorder(dt, -DQS)
  
  return(dt)
  
}
source("R/quality/calculate_DQS_v1.R")

ranking <- calculate_DQS_v1(statistics)
top50 <- ranking[1:50]

top50[
  ,
  .(
    Rank = 1:.N,
    `Indicator Code`,
    `Indicator Name`,
    DQS,
    MissingScore,
    CountryScore,
    TemporalScore,
    ZeroScore
  )
]
library(ggplot2)

ggplot(top50,
       aes(
         x = reorder(`Indicator Name`, DQS),
         y = DQS
       )) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 50 World Bank Indicators by Data Quality Score",
    x = "",
    y = "DQS"
  ) +
  theme_minimal()
