library(httr2)
library(dplyr)

weather_response <- request(
  "https://archive-api.open-meteo.com/v1/archive"
) |>
  req_url_query(
    latitude = paste(region_coordinates$latitude, collapse = ","),
    longitude = paste(region_coordinates$longitude, collapse = ","),
    start_date = "2023-01-01",
    end_date = "2023-12-31",
    daily = paste(
      "temperature_2m_mean",
      "temperature_2m_max",
      "temperature_2m_min",
      "precipitation_sum",
      "rain_sum",
      "relative_humidity_2m_mean",
      sep = ","
    ),
    timezone = "America/Chicago"
  ) |>
  req_perform()

weather_data <- resp_body_json(weather_response)



length(weather_data)


#################################################################################
library(purrr)
library(tibble)
library(dplyr)

weather_regional <- map2_dfr(
  weather_data,
  region_coordinates$region,
  function(location_data, region_name) {

    as_tibble(
      lapply(location_data$daily, unlist)
    ) %>%
      mutate(
        region = region_name,
        time = as.Date(time),
        .before = 1
      )
  }
)

View(weather_regional)


#########################################################################

weather_regional %>%
  filter(time == as.Date("2023-07-15")) %>%
  select(
    region,
    temperature_2m_mean,
    precipitation_sum,
    relative_humidity_2m_mean
  )

view(weather_regional)

#########################################################################

library(dplyr)
library(lubridate)

weather_variation <- weather_regional %>%
  filter(month(time) %in% 6:9) %>%
  group_by(time) %>%
  summarise(
    temp_range = max(temperature_2m_mean) -
                 min(temperature_2m_mean),

    precip_range = max(precipitation_sum) -
                   min(precipitation_sum),

    humidity_range = max(relative_humidity_2m_mean) -
                     min(relative_humidity_2m_mean),

    .groups = "drop"
  )

summary(weather_variation)

######################################################################3

#aggregate daily data into weekly observations


weather_weekly <- weather_regional %>%
  mutate(
    week_start = floor_date(
      time,
      unit = "week",
      week_start = 7
    )
  ) %>%
  group_by(region, week_start) %>%
  summarise(
    avg_temp = mean(
      temperature_2m_mean, na.rm = TRUE
    ),
    total_precip = sum(
      precipitation_sum, na.rm = TRUE
    ),
    avg_humidity = mean(
      relative_humidity_2m_mean, na.rm = TRUE
    ),
    days = n(),
    .groups = "drop"
  ) %>%
  filter(days == 7)

View(weather_weekly)


############################################################################

# extract every available year
weather_response_full <- request(
  "https://archive-api.open-meteo.com/v1/archive"
) |>
  req_url_query(
    latitude = paste(region_coordinates$latitude, collapse = ","),
    longitude = paste(region_coordinates$longitude, collapse = ","),
    start_date = "2007-01-01",
    end_date = "2025-12-31",
    daily = paste(
      "temperature_2m_mean",
      "temperature_2m_max",
      "temperature_2m_min",
      "precipitation_sum",
      "rain_sum",
      "relative_humidity_2m_mean",
      sep = ","
    ),
    timezone = "America/Chicago"
  ) |>
  req_perform()

weather_data_full <- resp_body_json(weather_response_full)

#########################################################################

#combine each region into a single dataset

weather_regional_full <- map2_dfr(
  weather_data_full,
  region_coordinates$region,
  function(location_data, region_name) {

    as_tibble(
      lapply(location_data$daily, unlist)
    ) %>%
      mutate(
        region = region_name,
        time = as.Date(time),
        .before = 1
      )
  }
)

View(weather_regional_full)

saveRDS(
  weather_regional_full,
  "weather_regional_full.rds"
)

############################################################
# aggregate to week

library(dplyr)
library(lubridate)

weather_weekly_full <- weather_regional_full %>%
  mutate(
    week_start = floor_date(
      time,
      unit = "week",
      week_start = 7
    )
  ) %>%
  group_by(region, week_start) %>%
  summarise(
    avg_temp = mean(temperature_2m_mean, na.rm = TRUE),
    total_precip = sum(precipitation_sum, na.rm = TRUE),
    avg_humidity = mean(relative_humidity_2m_mean, na.rm = TRUE),
    days = n(),
    .groups = "drop"
  ) %>%
  filter(days == 7)

View(weather_weekly_full)

saveRDS(
  weather_weekly_full,
  "weather_weekly_full.rds"
)