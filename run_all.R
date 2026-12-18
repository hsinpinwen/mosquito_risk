# ============================================================
# West Nile Virus Prediction Project
# Main Data Processing Pipeline
#
# Run from the project root using:
# source("run_all.R")
# ============================================================

# 1. Process mosquito surveillance data
source("scripts/mosquito_csv_EDA.R")

# 2. Retrieve and aggregate historical weather data
source("scripts/Weather_API.R")

# 3. Merge mosquito surveillance and weather data
source("scripts/merge_data.R")


# 4. Verify the final dataset
cat("\n--- Data Processing Complete ---\n")

cat("Dimensions:", dim(merged_full), "\n")
cat("Regions:", length(unique(merged_full$region)), "\n")
cat("Missing values:", sum(is.na(merged_full)), "\n")

cat("Date range:",
    as.character(min(merged_full$week_start)),
    "to",
    as.character(max(merged_full$week_start)),
    "\n")

# Check that the dataset was created correctly
stopifnot(
  nrow(merged_full) > 0,
  length(unique(merged_full$region)) == 5,
  sum(is.na(merged_full)) == 0
)

cat("\nDataset successfully processed!\n")