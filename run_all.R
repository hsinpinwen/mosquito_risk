# Run_All.R
# Reproduce the complete data integration pipeline
# Run from the mosquito_risk directory

# Step 1: Process mosquito surveillance data
source("scripts/mosquito_csv_EDA.R")

# Step 2: Retrieve and process historical weather data
source("scripts/Weather_API.R")

# Step 3: Merge the datasets
source("scripts/merge_data.R")

source("scripts/merged.EDA.R")

# Verify the resulting dataset
print(dim(merged_full))
print(range(merged_full$week_start))
print(colSums(is.na(merged_full))) 


