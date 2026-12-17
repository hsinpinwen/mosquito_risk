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

#############################################################################

# install.packages(c("gt", "broom"))

library(gt)
library(broom)
library(dplyr)

regression_results <- tidy(logit_final) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    odds_ratio = exp(estimate),
    lower_ci = exp(estimate - 1.96 * std.error),
    upper_ci = exp(estimate + 1.96 * std.error),

    significance = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      TRUE ~ ""
    ),

    predictor = recode(
      term,
      "week_of_year" = "Week of Year",
      "I(week_of_year^2)" = "Week of Year (Squared)",
      "precip_lag1" = "Precipitation (1-week lag)",
      "precip_lag2" = "Precipitation (2-week lag)",
      "humidity_lag1" = "Humidity (1-week lag)",
      "temp_lag1" = "Temperature (1-week lag)",
      "prev_season_positivity" = "Previous Season Positivity"
    ),

    predictor = sub("^region", "Region: ", predictor),

    confidence_interval = sprintf(
      "%.2f – %.2f", lower_ci, upper_ci
    ),

    p_formatted = ifelse(
      p.value < 0.001,
      "<0.001",
      sprintf("%.3f", p.value)
    )
  )

regression_table <- regression_results %>%
  select(
    predictor,
    odds_ratio,
    confidence_interval,
    p_formatted,
    significance,
    p.value
  ) %>%
  gt() %>%
  tab_header(
    title = md("**Logistic Regression Results**"),
    subtitle = "Predictors of Elevated West Nile Virus Positivity"
  ) %>%
  cols_label(
    predictor = "Predictor",
    odds_ratio = "Odds Ratio",
    confidence_interval = "95% CI",
    p_formatted = "P-value",
    significance = "Significance"
  ) %>%
  fmt_number(
    columns = odds_ratio,
    decimals = 2
  ) %>%
  tab_style(
    style = list(
      cell_fill(color = "#E4EFE7"),
      cell_text(weight = "bold")
    ),
    locations = cells_body(
      rows = p.value < 0.05
    )
  ) %>%
  cols_hide(columns = p.value) %>%
  tab_source_note(
    source_note = "* p < 0.05; ** p < 0.01; *** p < 0.001"
  ) %>%
  tab_options(
    table.font.names = "Arial",
    table.font.size = px(14),
    data_row.padding = px(8),
    heading.background.color = "#F2F4F6",
    column_labels.font.weight = "bold"
  )

regression_table


#########################################

library(dplyr)
library(lubridate)

train_final <- model_data %>%
  filter(year(week_start) < 2025)

test_final <- model_data %>%
  filter(year(week_start) == 2025)

logit_validation <- glm(
  elevated ~
    region +
    week_of_year +
    I(week_of_year^2) +
    precip_lag1 +
    precip_lag2 +
    humidity_lag1 +
    temp_lag1 +
    prev_season_positivity,
  data = train_final,
  family = binomial()
)

summary(logit_validation)

test_final <- test_final %>%
  mutate(
    predicted_prob = predict(
      logit_validation,
      newdata = test_final,
      type = "response"
    ),
    predicted_class = ifelse(
      predicted_prob >= 0.40, 1, 0
    )
  )

conf_matrix <- table(
  Actual = factor(
    test_final$elevated,
    levels = c(0, 1),
    labels = c("Not Elevated", "Elevated")
  ),
  Predicted = factor(
    test_final$predicted_class,
    levels = c(0, 1),
    labels = c("Not Elevated", "Elevated")
  )
)

conf_matrix


library(dplyr)
library(ggplot2)
library(scales)

conf_matrix_2025 <- table(
  Actual = factor(
    test_final$elevated,
    levels = c(0, 1),
    labels = c("Not Elevated", "Elevated")
  ),
  Predicted = factor(
    test_final$predicted_class,
    levels = c(0, 1),
    labels = c("Not Elevated", "Elevated")
  )
)

conf_df_2025 <- as.data.frame(conf_matrix_2025) %>%
  group_by(Actual) %>%
  mutate(
    proportion = Freq / sum(Freq)
  ) %>%
  ungroup() %>%
  mutate(
    Outcome = case_when(
      Actual == "Not Elevated" & Predicted == "Not Elevated" ~ "True Negative",
      Actual == "Not Elevated" & Predicted == "Elevated" ~ "False Positive",
      Actual == "Elevated" & Predicted == "Not Elevated" ~ "False Negative",
      Actual == "Elevated" & Predicted == "Elevated" ~ "True Positive"
    ),
    label = paste0(
  Outcome, "\n",
  percent(proportion, accuracy = 0.1)
)
  )

confusion_plot_2025 <- ggplot(
  conf_df_2025,
  aes(x = Predicted, y = Actual, fill = proportion)
) +
  geom_tile(color = "white", linewidth = 2) +
  geom_text(
    aes(
      label = label,
      color = proportion > 0.6
    ),
    size = 4.5,
    lineheight = 1.1
  ) +
  scale_color_manual(
    values = c("FALSE" = "#203040", "TRUE" = "white")
  ) +
  scale_fill_gradient(
    low = "#F0F5F9",
    high = "#245A81",
    limits = c(0, 1)
  ) +
  scale_y_discrete(limits = rev) +
  coord_equal() +
  labs(
    title = "Logistic Regression: 2025 Validation",
    subtitle = paste(
      "Trained on pre-2025 data",
      "Outcome threshold: 15% | Decision threshold: 40%",
      sep = "\n"
    ),
    x = "Predicted Classification",
    y = "Observed Classification",
    caption = "Percentages calculated within observed outcome categories."
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 17),
    plot.subtitle = element_text(color = "gray40"),
    axis.title = element_text(face = "bold"),
    plot.caption = element_text(color = "gray40", size = 10)
  )

confusion_plot_2025

ggsave(
  filename = "confusion_matrix_2025.png",
  plot = confusion_plot_2025,
  width = 7,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# install.packages("pROC")

library(pROC)

roc_2025 <- roc(
  response = test_final$elevated,
  predictor = test_final$predicted_prob,
  levels = c(0, 1),
  direction = "<"
)

auc_2025 <- auc(roc_2025)

auc_2025