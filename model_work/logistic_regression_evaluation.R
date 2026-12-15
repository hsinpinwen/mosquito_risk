# Logistic regression model evaluation
# Comparison of classification thresholds

# Results obtained from the 2025 test data
# 0 = Low risk; 1 = Elevated risk

cm_logit_05 <- matrix(
  c(54, 5, 10, 21),
  nrow = 2, byrow = TRUE
)

cm_logit_04 <- matrix(
  c(53, 6, 8, 23),
  nrow = 2, byrow = TRUE
)

# Function to calculate performance metrics
calculate_metrics <- function(cm) {
  TN <- cm[1, 1]
  FP <- cm[1, 2]
  FN <- cm[2, 1]
  TP <- cm[2, 2]
  
  c(
    Accuracy = (TP + TN) / sum(cm),
    Sensitivity = TP / (TP + FN),
    Specificity = TN / (TN + FP),
    Precision = TP / (TP + FP),
    F1 = 2 * TP / (2 * TP + FP + FN)
  )
}

# Compare classification thresholds
results <- rbind(
  Logistic_0.5 = calculate_metrics(cm_logit_05),
  Logistic_0.4 = calculate_metrics(cm_logit_04)
)

print(round(results, 3))

# Interpretation:
# The 0.4 threshold improves sensitivity,
# accuracy and F1 score, with a small
# reduction in specificity.
# This may be preferable for public health
# surveillance, where missing elevated-risk
# weeks is an important concern.