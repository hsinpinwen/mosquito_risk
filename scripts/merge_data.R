library(dplyr)
library(lubridate)
# test on one year
##merged_2023 <- mosquito_weekly %>%
  #left_join(
    #weather_weekly,
    #by = c("region", "week_start")
 # )

#View(merged_2023)

# complete merge
# Keep mosquito observations within the weather date range
mosquito_overlap <- mosquito_weekly_full %>%
  filter(
    week_start >= min(weather_weekly_full$week_start),
    week_start <= max(weather_weekly_full$week_start)
  )

# Merge by geographic region and surveillance week
merged_full <- mosquito_overlap %>%
  left_join(
    weather_weekly_full,
    by = c("region", "week_start")
  )

# View(merged_full)

saveRDS(
  merged_full,
  "data/processed/merged_full.rds"
)



