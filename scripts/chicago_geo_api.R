# Download Chicago GeoJSON only if it isn't already saved locally

library(sf)

geojson_path <- "data/chicago_areas.geojson"
geojson_url <- paste0(
  "https://data.cityofchicago.org/resource/igwz-8jzy.geojson",
  "?$limit=50000"
)

dir.create(dirname(geojson_path), recursive = TRUE, showWarnings = FALSE)

if (!file.exists(geojson_path)) {
  message("GeoJSON not found. Downloading Chicago community areas...")
  
  download.file(
    geojson_url,
    destfile = geojson_path,
    mode = "wb"
  )
} else {
  message("Using existing GeoJSON: ", geojson_path)
}

chicago_areas <- st_read(geojson_path, quiet = TRUE)