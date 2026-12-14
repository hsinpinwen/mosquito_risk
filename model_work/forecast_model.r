library(dplyr)
library(lubridate)

merged_full <- readRDS("data/processed/merged_full.rds")

weather_weekly_full <- readRDS(
  "data/processed/weather_weekly_full.rds"
)

# Previous-season positivity
previous_season <- merged_full %>%
  mutate(year = year(week_start)) %>%
  group_by(region, year) %>%
  summarise(
    prev_season_positivity =
      sum(positive_tests) / sum(total_tests),
    .groups = "drop"
  ) %>%
  mutate(year = year + 1)


# Lagged weather
weather_lagged <- weather_weekly_full %>%
  arrange(region, week_start) %>%
  group_by(region) %>%
  mutate(
    precip_lag1 = lag(total_precip, 1),
    precip_lag2 = lag(total_precip, 2),
    humidity_lag1 = lag(avg_humidity, 1),
    temp_lag1 = lag(avg_temp, 1)
  ) %>%
  ungroup()

# ADDED
# Typical lagged weather by region and week of year 
# (to be used for future weeks)
weather_typical <- weather_lagged %>%
  mutate(week_of_year = epiweek(week_start)) %>%
  group_by(region, week_of_year) %>%
  summarise(
    precip_lag1 = mean(precip_lag1,   na.rm = TRUE),
    precip_lag2 = mean(precip_lag2,   na.rm = TRUE),
    humidity_lag1 = mean(humidity_lag1, na.rm = TRUE),
    temp_lag1= mean(temp_lag1,     na.rm = TRUE),
    .groups = "drop"
  )

# Modeling dataset
model_data <- merged_full %>%
  mutate(
    year = year(week_start),
    week_of_year = epiweek(week_start),
    elevated = as.integer(positivity_rate >= 0.15)
  ) %>%
  left_join(
    previous_season,
    by = c("region", "year")
  ) %>%
  left_join(
    weather_lagged %>%
      select(
        region, week_start,
        precip_lag1, precip_lag2,
        humidity_lag1, temp_lag1
      ),
    by = c("region", "week_start")
  ) %>%
  filter(
    if_all(
      c(
        prev_season_positivity,
        precip_lag1,
        precip_lag2,
        humidity_lag1,
        temp_lag1
      ),
      ~ !is.na(.x)
    )
  ) %>%
  mutate(region = factor(region))


# Fit final model using all available years
logit_final <- glm(
  elevated ~
    region +
    week_of_year +
    I(week_of_year^2) +
    precip_lag1 +
    precip_lag2 +
    humidity_lag1 +
    temp_lag1 +
    prev_season_positivity,
  data = model_data,
  family = binomial()
)

summary(logit_final)

predict_wnv_week <- function(region_name, target_week) {

  target_week <- as.Date(target_week)

  # Check that week starts on Sunday
  if (is.na(target_week) ||
      target_week != floor_date(
        target_week, "week", week_start = 7
      )) {
    stop("Please select a Sunday as the week start.")
  }

  # Retrieve previous-season positivity
  previous_year <- year(target_week) - 1

  prev_data <- previous_season %>%
    filter(
      region == region_name,
      year == year(target_week)
    )

  if (nrow(prev_data) != 1) {
    stop("Previous-season positivity is unavailable.")
  }

  # Retrieve historical weather predictors
  weather_data <- weather_lagged %>%
    filter(
      region == region_name,
      week_start == target_week
    )

  if (nrow(weather_data) != 1) {
    stop("Weather data are unavailable for this week.")
  }

  # Construct model inputs
  new_data <- data.frame(
    region = factor(
      region_name,
      levels = levels(model_data$region)
    ),
    week_of_year = epiweek(target_week),
    precip_lag1 = weather_data$precip_lag1,
    precip_lag2 = weather_data$precip_lag2,
    humidity_lag1 = weather_data$humidity_lag1,
    temp_lag1 = weather_data$temp_lag1,
    prev_season_positivity =
      prev_data$prev_season_positivity
  )

  if (anyNA(new_data)) {
    stop("One or more required predictors are missing.")
  }

  # Predict probability of elevated positivity
  predicted_prob <- as.numeric(
    predict(
      logit_final,
      newdata = new_data,
      type = "response"
    )
  )

  # Classify using decision threshold = 0.4
  predicted_class <- ifelse(
    predicted_prob >= 0.4,
    "Elevated",
    "Low"
  )

  # Return result
  data.frame(
    region = region_name,
    week_start = target_week,
    predicted_probability = predicted_prob,
    predicted_class = predicted_class
  )
}

# Test prediction function
predict_wnv_week(
  region_name = "Northwest",
  target_week = as.Date("2025-08-03")
)

dir.create("model_work/models", showWarnings = FALSE)

saveRDS(
  logit_final,
  "model_work/models/logit_elevated_15.rds"
)


# test

prediction <- predict_wnv_week(
  region_name = "Northwest",
  target_week = as.Date("2025-08-03")
)

print(prediction)

# save model and prediction data
dir.create("model_work/models", recursive = TRUE, showWarnings = FALSE)

saveRDS(
  list(
    model = logit_final,
    previous_season = previous_season,
    weather_lagged = weather_lagged,
    weather_typical = weather_typical, # ADDED
    region_levels = levels(model_data$region)
  ),
  "model_work/models/logit_elevated_15_bundle.rds"
)

