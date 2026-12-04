library(dplyr)
library(ggplot2)
library(lubridate)

merged_full <- readRDS(
  "data/processed/merged_full.rds"
)

eda <- merged_full %>%
  mutate(
    positive_per_100 = 100 * positivity_rate,
    year = year(week_start),
    month = month(week_start, label = TRUE),
    week_of_year = epiweek(week_start)
  )

View(eda)


###############################

summary(eda$positive_per_100)

eda %>%
  summarise(
    min_rate = min(positive_per_100),
    median_rate = median(positive_per_100),
    mean_rate = mean(positive_per_100),
    max_rate = max(positive_per_100),
    pct_zero = 100 * mean(positive_tests == 0),
    median_tests = median(total_tests)
  )

ggplot(eda, aes(x = positive_per_100)) +
  geom_histogram(
    binwidth = 5,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "Distribution of Weekly WNV Positivity",
    x = "Positive mosquito pools per 100 tested",
    y = "Number of region-weeks"
  ) +
  theme_minimal()

############################

#does positivity vary by time of year?

seasonal <- eda %>%
  group_by(week_of_year) %>%
  summarise(
    total_positive = sum(positive_tests),
    total_tested = sum(total_tests),
    positive_per_100 =
      100 * total_positive / total_tested,
    .groups = "drop"
  )

ggplot(
  seasonal,
  aes(x = week_of_year, y = positive_per_100)
) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue") +
  labs(
    title = "Seasonal Variation in WNV Positivity",
    x = "Epidemiological week",
    y = "Positive mosquito pools per 100 tested"
  ) +
  theme_minimal()

#############################################
#does positivity rate vary by temp

ggplot(
  eda,
  aes(x = avg_temp, y = positive_per_100)
) +
  geom_point(
    aes(size = total_tests),
    alpha = 0.3,
    color = "steelblue"
  ) +
  geom_smooth(
    aes(weight = total_tests),
    method = "loess",
    se = FALSE,
    color = "red"
  ) +
  labs(
    title = "Temperature vs. WNV Positivity",
    x = "Average weekly temperature (°C)",
    y = "Positive mosquito pools per 100 tested",
    size = "Pools tested"
  ) +
  theme_minimal()


###################################################3

# does positivity rate vary by the year?

library(dplyr)
library(ggplot2)
library(lubridate)

yearly_positivity <- merged_full %>%
  mutate(year = year(week_start)) %>%
  group_by(year) %>%
  summarise(
    total_tests = sum(total_tests),
    positive_tests = sum(positive_tests),
    positive_per_100 = 100 * positive_tests / total_tests,
    .groups = "drop"
  )

View(yearly_positivity)

ggplot(yearly_positivity,
       aes(x = year, y = positive_per_100)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2.5) +
  scale_x_continuous(breaks = 2007:2025) +
  labs(
    title = "Annual West Nile Virus Positivity in Chicago",
    subtitle = "2007–2025, across five geographic regions",
    x = "Year",
    y = "Positive mosquito pools per 100 tested"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


### explore why it varies by year

library(dplyr)
library(lubridate)
library(ggplot2)

# Annual WNV positivity during mosquito season
annual_wnv <- merged_full %>%
  mutate(
    year = year(week_start),
    month = month(week_start)
  ) %>%
  filter(month %in% 6:9) %>%
  group_by(year) %>%
  summarise(
    positive_per_100 =
      100 * sum(positive_tests) / sum(total_tests),
    .groups = "drop"
  )

# Annual weather conditions during mosquito season
annual_weather <- weather_weekly_full %>%
  mutate(
    year = year(week_start),
    month = month(week_start)
  ) %>%
  filter(month %in% 6:9) %>%
  group_by(year) %>%
  summarise(
    avg_temp = mean(avg_temp),
    avg_weekly_precip = mean(total_precip),
    avg_humidity = mean(avg_humidity),
    .groups = "drop"
  )

# Combine annual summaries
annual_comparison <- annual_wnv %>%
  left_join(annual_weather, by = "year")

View(annual_comparison)

write.csv(
  annual_comparison,
  "data/processed/annual_comparison.csv",
  row.names = FALSE
)

annual_comparison %>%
  filter(year %in% c(2012, 2016, 2023, 2025))

ggplot(annual_comparison,
       aes(x = avg_temp, y = positive_per_100)) +
  geom_point(color = "steelblue", size = 3) +
  geom_text(
    aes(label = year),
    vjust = -0.8,
    size = 3,
    check_overlap = TRUE
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "red"
  ) +
  labs(
    title = "Summer Temperature vs. WNV Positivity",
    subtitle = "Chicago, June–September, 2007–2025",
    x = "Average temperature (°C)",
    y = "Positive mosquito pools per 100 tested"
  ) +
  theme_minimal()


library(dplyr)
library(tidyr)
library(ggplot2)

annual_comparison %>%
  select(
    year,
    positive_per_100,
    avg_weekly_precip,
    avg_humidity
  ) %>%
  pivot_longer(
    cols = c(avg_weekly_precip, avg_humidity),
    names_to = "weather_variable",
    values_to = "weather_value"
  ) %>%
  ggplot(aes(x = weather_value, y = positive_per_100)) +
  geom_point(aes(color = factor(year)), size = 2.5) +
  geom_text(
    aes(label = year),
    vjust = -0.8,
    size = 3,
    check_overlap = TRUE
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "black"
  ) +
  facet_wrap(
    ~ weather_variable,
    scales = "free_x",
    labeller = as_labeller(c(
      avg_weekly_precip = "Average Weekly Precipitation (mm)",
      avg_humidity = "Average Relative Humidity (%)"
    ))
  ) +
  labs(
    title = "Weather Conditions vs. Annual WNV Positivity",
    x = "Weather measurement",
    y = "Positive mosquito pools per 100 tested"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


############################

###########
# monthly positivity rates

library(dplyr)
library(lubridate)
library(ggplot2)

monthly_positivity <- merged_full %>%
  mutate(
    month = month(week_start, label = TRUE)
  ) %>%
  group_by(month) %>%
  summarise(
    total_tests = sum(total_tests),
    positive_tests = sum(positive_tests),
    n_observations = n(),
    positive_per_100 = 100 * positive_tests / total_tests,
    .groups = "drop"
  )

View(monthly_positivity)

ggplot(monthly_positivity,
       aes(x = month, y = positive_per_100)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Monthly WNV Positivity in Chicago",
    subtitle = "Pooled across 2007–2025",
    x = "Month",
    y = "Positive mosquito pools per 100 tested"
  ) +
  theme_minimal()