library(dplyr)
library(readr)
library(lubridate)

mosquito <- read_csv("data/raw/wnv-mosquitoes.csv")
names(mosquito)
# summarizing data by community area, counting the number of tests and positive tests, and the number of weeks observed
area_summary <- mosquito %>%
  filter(tolower(Result) %in% c("positive", "negative")) %>%
  group_by(`Community Area`) %>%
  summarise(
    total_tests = n(),
    positive_tests = sum(tolower(Result) == "positive"),
    weeks_observed = n_distinct(`Week Of`),
    .groups = "drop"
  ) %>%
  arrange(desc(total_tests))

View(area_summary)

write.csv(area_summary, "data/processed/area_summary.csv", row.names = FALSE)

#############################################################################################
# checking that the data is complete for each community area and year
yearly_coverage <- mosquito %>%
  filter(
    tolower(Result) %in% c("positive", "negative"),
    !is.na(`Community Area`)
  ) %>%
  group_by(`Community Area`, Year) %>%
  summarise(
    total_tests = n(),
    positive_tests = sum(tolower(Result) == "positive"),
    weeks_observed = n_distinct(`Week Of`),
    .groups = "drop"
  ) %>%
  arrange(`Community Area`, Year)

View(yearly_coverage)
write.csv(yearly_coverage, "data/processed/yearly_coverage.csv", row.names = FALSE)



library(dplyr)
library(tibble)

###############################################################################################
# Proposed geographic grouping of Chicago community areas

region_groups <- list(

  "North & Lakeshore" = c(
    "ROGERS PARK", "WEST RIDGE", "UPTOWN",
    "LINCOLN SQUARE", "NORTH CENTER",
    "LAKE VIEW", "LINCOLN PARK", "NORTH PARK",
    "ALBANY PARK", "AVONDALE",
    "LOGAN SQUARE", "EDGEWATER"
  ),

  "Northwest" = c(
    "EDISON PARK", "NORWOOD PARK",
    "JEFFERSON PARK", "FOREST GLEN",
    "PORTAGE PARK", "IRVING PARK",
    "DUNNING", "MONTCLARE",
    "BELMONT CRAGIN", "HERMOSA", "OHARE"
  ),

  "West & Central" = c(
    "NEAR NORTH SIDE", "HUMBOLDT PARK",
    "WEST TOWN", "AUSTIN",
    "WEST GARFIELD PARK", "EAST GARFIELD PARK",
    "NEAR WEST SIDE", "NORTH LAWNDALE",
    "SOUTH LAWNDALE", "LOWER WEST SIDE",
    "LOOP", "NEAR SOUTH SIDE"
  ),

  "Southwest" = c(
    "GARFIELD RIDGE", "ARCHER HEIGHTS",
    "BRIGHTON PARK", "MCKINLEY PARK",
    "NEW CITY", "WEST ELSDON", "GAGE PARK",
    "CLEARING", "WEST LAWN", "CHICAGO LAWN",
    "WEST ENGLEWOOD", "BRIDGEPORT",
    "ASHBURN", "AUBURN GRESHAM", "BEVERLY",
    "WASHINGTON HEIGHTS", "MOUNT GREENWOOD",
    "MORGAN PARK"
  ),

  "South & Southeast" = c(
    "ARMOUR SQUARE", "DOUGLAS", "OAKLAND",
    "FULLER PARK", "GRAND BOULEVARD",
    "KENWOOD", "WASHINGTON PARK", "HYDE PARK",
    "WOODLAWN", "SOUTH SHORE", "CHATHAM",
    "AVALON PARK", "SOUTH CHICAGO", "BURNSIDE",
    "CALUMET HEIGHTS", "ROSELAND", "PULLMAN",
    "SOUTH DEERING", "EAST SIDE",
    "WEST PULLMAN", "RIVERDALE", "HEGEWISCH",
    "ENGLEWOOD", "GREATER GRAND CROSSING"
  )
)

# Convert the lists into a lookup table

region_lookup <- tibble(
  community_area = unlist(
    region_groups, use.names = FALSE
  ),
  region = rep(
    names(region_groups),
    lengths(region_groups)
  )
)

View(region_lookup)

###################################################################################
area_with_regions <- area_summary %>%
  mutate(
    community_area = toupper(
      trimws(as.character(`Community Area`))
    )
  ) %>%
  left_join(
    region_lookup,
    by = "community_area"
  )

# Check for areas that were not assigned
area_with_regions %>%
  filter(is.na(region)) %>%
  View()

# Summarize surveillance by region
region_summary <- area_with_regions %>%
  filter(!is.na(region)) %>%
  group_by(region) %>%
  summarise(
    communities = n(),
    total_tests = sum(total_tests),
    positive_tests = sum(positive_tests),
    positivity_rate = positive_tests / total_tests,
    .groups = "drop"
  )

View(region_summary)

write.csv(region_summary, "data/processed/region_summary.csv", row.names = FALSE)

#######################################################################3
# checking latutide and longitudes
names(mosquito)[
  grepl(
    "lat|lon|location|trap|community",
    names(mosquito),
    ignore.case = TRUE
  )
]

mosquito %>%
  select(
    `Community Area`,
    Trap,
    Latitude,
    Longitude
  ) %>%
  distinct() %>%
  head(10)

###################################################################

# Matches each mosquito observation to one of our five regions using region_lookup.
#Keeps each trap once so traps with more test records don't disproportionately influence the representative coordinates.
#Calculates the median latitude and longitude for traps in each region.
#Counts the distinct traps in each region.

region_coordinates <- mosquito %>%
  mutate(
    community_area = toupper(trimws(`Community Area`))
  ) %>%
  left_join(region_lookup, by = "community_area") %>%
  filter(!is.na(region)) %>%
  select(region, Trap, Latitude, Longitude) %>%
  filter(
    between(Latitude, 41, 43),
    between(Longitude, -89, -87)
  ) %>%
  distinct(region, Trap, .keep_all = TRUE) %>%
  group_by(region) %>%
  summarise(
    latitude = median(Latitude),
    longitude = median(Longitude),
    n_traps = n(),
    .groups = "drop"
  )

View(region_coordinates)

########################################################################
# test merge

mosquito_weekly <- mosquito %>%
  mutate(
    community_area = toupper(trimws(`Community Area`)),
    week_start = as.Date(parse_date_time(
      as.character(`Week Of`),
      orders = c("ymd HMS", "mdy HMS", "ymd", "mdy")
    )),
    result_clean = tolower(trimws(Result))
  ) %>%
  left_join(region_lookup, by = "community_area") %>%
  filter(
    year(week_start) == 2023,
    !is.na(region),
    result_clean %in% c("positive", "negative")
  ) %>%
  group_by(region, week_start) %>%
  summarise(
    total_tests = n(),
    positive_tests = sum(result_clean == "positive"),
    positivity_rate = positive_tests / total_tests,
    .groups = "drop"
  )

View(mosquito_weekly)

###############################################################
# Extend weekly data to 2007-2023
library(readr)
library(dplyr)
library(lubridate)

mosquito_weekly_full <- mosquito %>%
  mutate(
    community_area = toupper(trimws(`Community Area`)),
    week_start = as.Date(parse_date_time(
      as.character(`Week Of`),
      orders = c("ymd HMS", "mdy HMS", "ymd", "mdy")
    )),
    result_clean = tolower(trimws(Result))
  ) %>%
  left_join(region_lookup, by = "community_area") %>%
  filter(
    !is.na(region),
    result_clean %in% c("positive", "negative")
  ) %>%
  group_by(region, week_start) %>%
  summarise(
    total_tests = n(),
    positive_tests = sum(result_clean == "positive"),
    positivity_rate = positive_tests / total_tests,
    mosquito_num= sum(Mosquitoes, na.rm = TRUE),
    mean_pool_size= mean(Mosquitoes, na.rm = TRUE),
    max_pool_size= max(Mosquitoes, na.rm = TRUE),
    n_traps= n_distinct(Trap),
    .groups = "drop"
  )

# View(mosquito_weekly_full)


