library(sf)
library(dplyr)
library(stringr)
library(tibble)

chicago_areas <- st_read(
  "data/chicago_areas.geojson",
  quiet = TRUE
)

names(chicago_areas)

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

clean_name <- function(x) {
  str_to_upper(str_squish(x))
}

region_lookup <- tibble(
  community_area = unlist(region_groups, use.names = FALSE),
  region = rep(names(region_groups), lengths(region_groups))
) |>
  mutate(community_area = clean_name(community_area))

chicago_areas <- chicago_areas |>
  mutate(community_area = clean_name(community)) |>
  left_join(region_lookup, by = "community_area")


chicago_areas |>
  st_drop_geometry() |>
  filter(is.na(region)) |>
  distinct(community_area)
