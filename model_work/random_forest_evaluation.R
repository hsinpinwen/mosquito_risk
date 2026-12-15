# Random Forest Reproducibility and Performance Evaluation
# Author: Yaa Adoma Kwapong
# Project: West Nile Virus Risk Prediction

# 1. Load required packages

library(dplyr)
library(lubridate)
library(ranger)
library(ggplot2)

# 2. Reproduce the original random forest analysis

source("model_work/prelim_rf.R", print.eval = TRUE)

# 3. Calculate additional performance metrics

sensitivity <- cm[2, 2] / sum(cm[2, ])

specificity <- cm[1, 1] / sum(cm[1, ])

precision <- cm[2, 2] / sum(cm[, 2])

f1_score <- 2 * precision * sensitivity /
  (precision + sensitivity)

performance <- data.frame(
  Accuracy = sum(diag(cm)) / sum(cm),
  Sensitivity = sensitivity,
  Specificity = specificity,
  Precision = precision,
  F1_Score = f1_score
)

print(round(performance, 3))

# 4. Examine misclassified observations

misclassified <- test %>%
  filter(positivity_category != predicted_category) %>%
  select(
    region,
    week_start,
    positivity_rate,
    positivity_category,
    prob_elevated,
    predicted_category
  )

print(misclassified, n = Inf)

# 5. Visualize predicted probabilities by region

rf_plot <- ggplot(
  test,
  aes(x = week_start,
      y = prob_elevated,
      color = positivity_category)
) +
  geom_point(size = 3) +
  geom_hline(
    yintercept = 0.5,
    linetype = "dashed"
  ) +
  facet_wrap(~ region) +
  labs(
    title = "Random Forest Predictions by Region",
    x = "Surveillance Week",
    y = "Predicted Probability of Elevated Positivity",
    color = "Actual Category"
  ) +
  theme_minimal()

print(rf_plot)

# 6. Interpretation

# The preliminary random forest classifier achieved
# an accuracy of 74.4%, sensitivity of 38.7%,
# specificity of 93.2%, and F1 score of 0.511.

# The model missed 19 of 31 observations with
# elevated mosquito-pool positivity.

# # The relatively low sensitivity highlights an
# opportunity to improve the detection of elevated
# mosquito-pool positivity.

# These findings underscore the importance of
# considering sensitivity alongside overall accuracy
# when selecting a model for public health surveillance.