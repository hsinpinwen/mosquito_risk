# Predicting West Nile Virus Activity in Chicago

This project combines historical mosquito surveillance and weather data to predict elevated West Nile virus (WNV) positivity among tested mosquito pools in Chicago. Our analysis is presented through an interactive R Shiny dashboard that allows users to explore historical trends and generate model-based predictions for selected geographic regions and dates.

**Published dashboard:** https://hsinpinwen.shinyapps.io/mosquito_risk/

The model predicts the probability that at least 15% of tested mosquito pools in a given region-week are WNV-positive. These predictions do not directly represent human WNV infection risk.

## Data Sources

### 1. Chicago WNV Mosquito Surveillance Data

Source: [Chicago Data Portal](https://data.cityofchicago.org/Health-Human-Services/West-Nile-Virus-WNV-Mosquito-Test-Results/jqe8-8r6s)

The dataset contains mosquito test results, surveillance dates, geographic identifiers, and trap locations from 2007 onward.

We used these observations to calculate weekly mosquito-pool positivity across five geographic regions of Chicago.

### 2. Open-Meteo Historical Weather API

Source: [Open-Meteo Historical Weather API](https://open-meteo.com/en/docs/historical-weather-api)

Historical daily weather measurements were retrieved for representative coordinates within each of the five geographic regions.

Variables include temperature, precipitation, and relative humidity.

The current analytical dataset includes weather and mosquito surveillance observations from 2007 through 2025.

## Project Structure

The main project files are organized as follows:

| File or Directory | Description |
|---|---|
| `run_all.R` | Runs the complete data-processing workflow |
| `scripts/mosquito_csv_EDA.R` | Cleans and aggregates mosquito surveillance data |
| `scripts/Weather_API.R` | Retrieves and aggregates historical weather data |
| `scripts/merge_data.R` | Merges mosquito surveillance and weather datasets |
| `scripts/merged.EDA.R` | Generates exploratory analyses and graphics |
| `scripts/community_setup.R` | Prepares geographic data for the dashboard |
| `scripts/predict_wnv_week.R` | Generates model predictions for selected regions and weeks |
| `data/raw/` | Original mosquito surveillance data |
| `data/processed/` | Cleaned and merged datasets |
| `model_work/` | Predictive modeling files and saved models |
| `app.R` | R Shiny dashboard application |

## Requirements

This project was developed using R.

RStudio or Positron can be used to execute the scripts and launch the Shiny application.

### Required Packages

Install the necessary packages in R:

```r
install.packages(c(
  "dplyr",
  "readr",
  "tibble",
  "tidyr",
  "lubridate",
  "purrr",
  "httr2",
  "ggplot2",
  "stringr",
  "sf",
  "shiny",
  "bslib",
  "leaflet",
  "leaflet.extras",
  "plotly",
  "scales",
  "rsconnect"
))
```

Additional packages may be required to rerun exploratory model comparisons.

## Running the Project

### Step 1: Clone the Repository

Clone the repository from GitHub:

```bash
git clone https://github.com/hsinpinwen/mosquito_risk.git
```

Open the project folder in RStudio or Positron.

Make sure the working directory is set to the repository's root directory:

```r
getwd()
```

### Step 2: Run the Data Processing Pipeline

The complete data-processing workflow can be executed using:

```r
source("run_all.R")
```

This script executes the following processing scripts in order:

1. `scripts/mosquito_csv_EDA.R`
2. `scripts/Weather_API.R`
3. `scripts/merge_data.R`

These scripts clean the mosquito surveillance data, retrieve and aggregate historical weather information, and merge the datasets by geographic region and surveillance week.

The main processed dataset is saved as:

```text
data/processed/merged_full.rds
```

**Note:** Running the weather processing script requires an internet connection because it retrieves data from the Open-Meteo API.

### Step 3: Inspect the Processed Dataset

The final merged dataset can be loaded using:

```r
merged_full <- readRDS("data/processed/merged_full.rds")

View(merged_full)
dim(merged_full)
colSums(is.na(merged_full))
```

The analytical dataset contains 1,670 region-week observations across five geographic regions of Chicago, covering 2007–2025.

### Step 4: Run Exploratory Analysis (Optional)

To regenerate the exploratory analysis separately, run:

```r
source("scripts/merged.EDA.R")
```

The resulting graphics are saved in the project's EDA figures directory.

### Step 5: Launch the Shiny Dashboard

From the repository's root directory, run:

```r
shiny::runApp(".")
```

The dashboard will open locally.

Alternatively, access the published application:

https://hsinpinwen.shinyapps.io/mosquito_risk/

## Dashboard Features

The Shiny application contains three primary components.

### 1. Geographic Predictions

Users can select a geographic region of Chicago and a date to generate a predicted probability of elevated WNV mosquito-pool positivity.

The dashboard uses a fitted logistic regression model incorporating geographic region, seasonality, previous-week weather conditions, and previous-season surveillance activity.

Predicted probabilities of at least 0.40 are classified as elevated.

### 2. Exploratory Data Analysis

Interactive plots allow users to examine historical relationships between WNV positivity, mosquito testing, and environmental conditions.

### 3. Historical Surveillance Data

Users can explore historical mosquito surveillance and weather observations by geographic region, year, and variable.

## Predictive Model

The final dashboard uses a logistic regression model trained on observations from 2008–2025.

The fitted model and supporting prediction inputs are stored in:

```text
model_work/models/logit_elevated_15_bundle.rds
```

The dashboard loads the saved model rather than retraining it every time a user generates a prediction.

The `run_all.R` script reproduces the processed analytical dataset but does not automatically refit the deployed logistic regression model.

### Forecasting Limitations

Predictions depend on the availability of historical weather and mosquito surveillance information.

When updated inputs are unavailable, the dashboard uses historical fallback values. Predictions extending beyond 2026 should therefore be interpreted as exploratory projections rather than reliable prospective forecasts.

Additionally, the model predicts elevated positivity among tested mosquito pools, not human WNV infection incidence.

## Troubleshooting

**File not found:** Confirm that the working directory is the repository's root directory and that the required data files are present.

**Missing package:** Install the package identified in the R error message.

**Weather API error:** Check your internet connection and the requested date range in `scripts/Weather_API.R`.

**Shiny model-loading error:** Confirm that the saved model bundle exists in `model_work/models/`.

## Additional Documentation

For a detailed explanation of geographic aggregation, exploratory analysis, feature engineering, model evaluation, and limitations, see the final project writeup in `proposal_and_writeup/`.