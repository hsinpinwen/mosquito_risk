library(dplyr)
library(lubridate)
library(ranger)

# 1. Load our existing processed datasets
merged_full <- readRDS("data/processed/merged_full.rds")
weather_weekly_full <- readRDS(
  "data/processed/weather_weekly_full.rds"
)

# 2. Create lagged weather predictors

weather_lagged <- weather_weekly_full %>%
  arrange(region, week_start) %>%
  group_by(region) %>%
  mutate(
    precip_lag1 = lag(total_precip, 1),
    precip_lag2 = lag(total_precip, 2),
    humidity_lag1 = lag(avg_humidity, 1),
    temp_lag1 = lag(avg_temp, 1)
  ) %>%
  ungroup() %>%
  select(
    region, week_start,
    precip_lag1, precip_lag2,
    humidity_lag1, temp_lag1
  )



# Create modeling dataset
model_data <- merged_full %>%
  left_join(
    weather_lagged,
    by = c("region", "week_start")
  ) %>%
  mutate(
    year = year(week_start),
    week_of_year = epiweek(week_start),
    region = factor(region)
  ) %>%
  filter(
    !is.na(precip_lag1),
    !is.na(precip_lag2),
    !is.na(humidity_lag1),
    !is.na(temp_lag1)
  )

# Training data: 2007–2023
train <- model_data %>%
  filter(year <= 2023)

# Testing data: 2024–2025
test <- model_data %>%
  filter(year >= 2024) %>%
  mutate(
    observed_positivity_pct = 100 * positivity_rate
  )

set.seed(123)

rf_baseline <- ranger(
  positivity_rate ~ region + week_of_year,
  data = train,
  num.trees = 500,
  min.node.size = 10
)

baseline_predictions <- 100 * predict(
  rf_baseline,
  data = test
)$predictions

baseline_mae <- mean(abs(
  baseline_predictions -
  test$observed_positivity_pct
))

baseline_mae


# Random forest with weather predictors
set.seed(123)

rf_weather <- ranger(
  positivity_rate ~
    region +
    week_of_year +
    precip_lag1 +
    precip_lag2 +
    humidity_lag1 +
    temp_lag1,
  data = train,
  num.trees = 500,
  min.node.size = 10
)

weather_predictions <- 100 * predict(
  rf_weather,
  data = test
)$predictions

# Compare MAEs
data.frame(
  Model = c("Baseline", "Baseline + Weather"),
  MAE = c(
    mean(abs(baseline_predictions -
             test$observed_positivity_pct)),
    mean(abs(weather_predictions -
             test$observed_positivity_pct))
  )
)

###############################################################################

# create a binary variable out of positivity_rate for classification

model_data <- model_data %>%
  mutate(
    positivity_category = factor(
      if_else(positivity_rate >= 0.15,
              "Elevated", "Low"),
      levels = c("Low", "Elevated")
    )
  )

# Split by year
train <- model_data %>%
  filter(year <= 2024)

test <- model_data %>%
  filter(year == 2025)

# Check how balanced the outcome is
train %>%
  count(positivity_category) %>%
  mutate(percent = 100 * n / sum(n))

library(ranger)

set.seed(123)

rf_class <- ranger(
  positivity_category ~
    region +
    week_of_year +
    precip_lag1 +
    precip_lag2 +
    humidity_lag1 +
    temp_lag1,
  data = train,
  num.trees = 500,
  min.node.size = 10,
  probability = TRUE,
  importance = "permutation"
)

# Probability that positivity is elevated
test$prob_elevated <- predict(
  rf_class,
  data = test
)$predictions[, "Elevated"]

# Classify using a 50% probability cutoff
test$predicted_category <- factor(
  if_else(test$prob_elevated >= 0.5,
          "Elevated", "Low"),
  levels = c("Low", "Elevated")
)

# View results
test %>%
  select(
    region,
    week_start,
    positivity_rate,
    positivity_category,
    prob_elevated,
    predicted_category
  ) %>%
  head(15)

# Confusion matrix
cm <- table(
  Actual = test$positivity_category,
  Predicted = test$predicted_category
)

cm

# Accuracy
accuracy <- mean(
  test$positivity_category ==
    test$predicted_category
)

accuracy

####################################################################

# make logistic regression