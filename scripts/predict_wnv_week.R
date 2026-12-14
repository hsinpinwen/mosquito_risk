predict_wnv_week <- function(region_name, target_date, model_bundle) {
  target_date <- as.Date(target_date)
  
  # Convert the selected date to the Sunday starting that week
  target_week <- lubridate::floor_date(
    target_date,
    unit = "week",
    week_start = 7
  )
  
  # ADDED
  # Use the latest available year if the target year is beyond the data
  lookup_year <- min(
    lubridate::year(target_week),
    max(model_bundle$previous_season$year)
  )
  prev_data <- model_bundle$previous_season |>
    dplyr::filter(
      region == region_name,
      year == lookup_year
    )
  
  weather_data <- model_bundle$weather_lagged |>
    dplyr::filter(
      region == region_name,
      week_start == target_week
    )
  
  # ADDED 
  # If no observed weather exists (future week), use typical weather
  if (nrow(weather_data) != 1) {
    weather_data <- model_bundle$weather_typical |>
      dplyr::filter(
        region == region_name,
        week_of_year == lubridate::epiweek(target_week))
  }
  
  if (nrow(prev_data) != 1) {
    stop("Previous-season positivity is unavailable for this region and week.")
  }
  
  if (nrow(weather_data) != 1) {
    stop("Weather data is unavailable for this week.")
  }
  
  new_data <- data.frame(
    region = factor(
      region_name,
      levels = model_bundle$region_levels
    ),
    week_of_year = lubridate::epiweek(target_week),
    precip_lag1 = weather_data$precip_lag1,
    precip_lag2 = weather_data$precip_lag2,
    humidity_lag1 = weather_data$humidity_lag1,
    temp_lag1 = weather_data$temp_lag1,
    prev_season_positivity = prev_data$prev_season_positivity
  )
  
  if (anyNA(new_data)) {
    stop("One or more required prediction inputs are missing.")
  }
  
  probability <- as.numeric(
    predict(
      model_bundle$model,
      newdata = new_data,
      type = "response"
    )
  )
  
  data.frame(
    region = region_name,
    week_start = target_week,
    predicted_probability = probability,
    predicted_class = ifelse(probability >= 0.4, "Elevated", "Low")
  )
}
