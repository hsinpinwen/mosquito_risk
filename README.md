# West Nile Virus Prediction Project

## Project Overview

Our project aims to develop an interactive R Shiny dashboard that uses historical weather and mosquito surveillance data to predict West Nile virus (WNV) activity in Chicago.

We are integrating mosquito surveillance records with historical climate measurements to investigate how temperature, precipitation, and humidity relate to WNV positivity.

Published dashboard can be found following this [link](https://hsinpinwen.shinyapps.io/mosquito_risk/)

## Data Sources

**1. Chicago West Nile Virus Mosquito Surveillance Data**

Source: [Chicago Data Portal](https://data.cityofchicago.org/Health-Human-Services/West-Nile-Virus-WNV-Mosquito-Test-Results/jqe8-8r6s)

- Contains mosquito test results, species, surveillance dates, trap locations, and geographic identifiers.
- Available from 2007 onward, including observations through 2026.
- Used to calculate the number of positive mosquito pools and total tested pools.

**2. Open-Meteo Historical Weather API**

Source: [Open-Meteo Historical Weather API](https://open-meteo.com/en/docs/historical-weather-api)

- Retrieved daily historical weather data for 2007–2025.
- Variables include mean, maximum, and minimum temperature, precipitation, rainfall, and relative humidity.
- Weather measurements were obtained for five geographic locations within Chicago.

## Data Processing Workflow

### 1. Geographic Grouping

We grouped Chicago community areas into five broader geographic regions:

- North & Lakeshore
- Northwest
- West & Central
- Southwest
- South & Southeast

A lookup table (`region_lookup`) assigns each community area to its corresponding region.

Using the Chicago mosquito surveillance dataset, we identified unique mosquito traps within each region and calculated the median latitude and longitude of their locations.

These coordinates were used to request regional weather measurements from Open-Meteo.

### 2. Weather Data Collection and Aggregation

Historical daily weather measurements were retrieved for the five representative regional coordinates using the Open-Meteo API and the `httr2` package.

The individual API responses were combined into one table using `purrr::map2_dfr()`, with a region identifier attached to each observation.

Daily observations were then aggregated into weekly summaries containing:

- Average temperature
- Total precipitation
- Average relative humidity

Weeks were defined as beginning on Sunday to align with the Chicago mosquito surveillance data. Only complete seven-day weather weeks were retained.

### 3. Mosquito Surveillance Data Processing

The mosquito surveillance data were cleaned and assigned to the five geographic regions using `region_lookup`.

Records without valid positive or negative test results, or without an assigned region, were excluded.

The remaining observations were aggregated by region and surveillance week to calculate:

- Total number of tested mosquito pools
- Number of WNV-positive pools
- Proportion of tested pools that were positive

### 4. Data Integration

The processed mosquito surveillance and weather datasets were merged using two variables:

- `region`
- `week_start`

A left join was performed to retain surveillance observations within the available weather-data period.

## Current Results

As of November 30, 2026, we have successfully completed the initial data integration.

| Dataset | Observations | Description |
|---|---:|---|
| `weather_weekly` | 260 | Five regions × 52 complete weeks in 2023 |
| `mosquito_weekly` | 85 | Five regions × 17 surveillance weeks in 2023 |
| `merged_2023` | 85 | Successful initial merge with no missing values |
| `mosquito_weekly_full` | 1,760 | Regional weekly mosquito surveillance, 2007–2026 |
| `merged_full` | 1,670 | Regional weekly mosquito and weather data, 2007–2025 |

The final historical merged dataset contains nine variables and no missing values.

## Current Limitations

- The merged dataset contains weather measurements from the same week as the mosquito surveillance outcomes. Lagged weather predictors have not yet been created.
- Regional weather measurements represent a selected location within each region, not a geographic average across the entire region.
- Mosquito testing frequency varies by region and year.
- The current outcome describes WNV positivity among tested mosquito pools, not human infection incidence.

## Next Steps

1. Create lagged weather predictors to support forecasting.
2. Explore seasonal trends and relationships between weather variables and WNV positivity.
3. Develop and evaluate baseline predictive models.
4. Compare alternative machine learning approaches if feasible.
5. Integrate the cleaned data and fitted models into an interactive R Shiny dashboard.

## Programming Tools

- **R:** Data acquisition, processing, analysis, and modeling
- **httr2:** Historical weather API requests
- **dplyr:** Data cleaning, aggregation, and merging
- **purrr:** Functional programming and processing multiple API responses
- **lubridate:** Date manipulation and weekly aggregation
- **Shiny:** Planned dashboard development
- **Git/GitHub:** Version control and team collaboration

## Reproducibility

The data processing scripts are maintained in the shared GitHub repository.

The workflow consists of preparing the mosquito surveillance data and geographic assignments, retrieving regional weather data, aggregating both datasets to the weekly level, and merging them using common region and date identifiers.

Scripts and project documentation will continue to be updated as the forecasting model and dashboard are developed.

# Development Log — November 30, 2026

1. Geographic Grouping

Initially considered predicting WNV positivity by individual Chicago community area. However, exploratory analysis showed substantial differences in mosquito surveillance coverage:

64 community areas represented in the dataset.

Median of approximately 30 tested mosquito pools per community area per year.

Many community areas had very few tests per week.

County-level grouping would be too broad, since Chicago is primarily within Cook County.

Decision: Group community areas into five broader geographic regions to increase weekly sample sizes while preserving geographic variation:

North & Lakeshore

Northwest

West & Central

Southwest

South & Southeast

Created region_lookup to assign each community area to a region using left_join().

2. Selecting Weather Locations

Confirmed that the Chicago mosquito dataset contains trap-level latitude and longitude coordinates.

Joined trap locations with region_lookup.

Identified unique traps within each region.

Calculated median latitude and longitude across distinct traps for each region.

Stored the five representative coordinates in region_coordinates.

These coordinates were used to retrieve region-specific weather data from Open-Meteo.

3. Weather Data Collection

Used httr2 to retrieve daily weather observations for all five regional coordinates.

Variables included temperature, precipitation, rainfall, and relative humidity.

Initially tested API retrieval using 2023 data.

Used purrr::map2_dfr() to combine the five API responses into one data frame.

Compared regional weather measurements during June–September 2023.

Found generally small differences in temperature, but some variation in precipitation and humidity.

Decision: Retain five weather locations for now and evaluate their predictive usefulness later.

4. Weekly Data Aggregation

Weather data:

Used lubridate::floor_date() to create Sunday-based weekly dates.

Grouped by region and week_start.

Calculated weekly average temperature, total precipitation, and average humidity.

Retained complete seven-day weeks.

Mosquito data:

Assigned community areas to the five regions.

Filtered to valid positive and negative WNV tests.

Grouped by region and week_start.

Calculated total_tests, positive_tests, and positivity_rate.

5. Initial Merge (2023)

Merged mosquito and weather data using left_join() on region and week_start.

Results:

260 weather region-week observations.

85 mosquito region-week observations.

Final merged dataset: 85 rows × 9 columns.

No missing values.

Confirmed that the two datasets could be successfully integrated.

6. Full Historical Data Integration (2007–2025)

Expanded the weather API request to cover January 1, 2007, through December 31, 2025.

weather_weekly_full: 4,950 observations.

mosquito_weekly_full: 1,760 observations covering 2007–2026.

Restricted mosquito observations to the available weather period.

Merged both datasets using region and week_start.

Final merged_full dataset:

Property

Result

Observations

1,670

Variables

9

Regions

5

Date range

May 20, 2007 – September 28, 2025

Missing values

0

The merged dataset contains mosquito testing outcomes and same-week regional weather measurements.

7. Reproducibility and Repository Organization

Organized project files into:

scripts/: R scripts for data processing.

data/raw/: Original downloaded data.

data/processed/: Cleaned and aggregated datasets.

Tested the workflow from a fresh R session to ensure that other team members can reproduce the results.

Required execution order:

scripts/mosquito_csv_EDA.R — Process mosquito data and define regions.

scripts/Weather_API.R — Retrieve and aggregate weather data.

scripts/merge_data.R — Merge the datasets.

During testing, corrected file paths, added the missing lubridate dependency, and removed references to outdated 2023-only objects.

Successfully reproduced the full merged dataset (1,670 rows × 9 columns).

8. Next Steps

Create lagged weather variables for forecasting.

Explore relationships between weather conditions and WNV positivity.

Fit and evaluate baseline prediction models.

Compare machine learning approaches if time permits.

Develop the interactive R Shiny dashboard.

Current status: Data collection, geographic grouping, weekly aggregation, and historical merging are complete. Next phase: forecasting dataset preparation and modeling.
