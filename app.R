library(shiny)
library(leaflet)

# Loads and prepares chicago_areas using your existing setup script
source("scripts/community_setup.R")

region_colors <- c(
  "North & Lakeshore" = "#1b9e77",
  "Northwest" = "#d95f02",
  "West & Central" = "#7570b3",
  "Southwest" = "#e7298a",
  "South & Southeast" = "#66a61e"
)

ui <- fluidPage(
  titlePanel("Chicago Community Regions"),
  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput(
        "regions",
        "Show regions",
        choices = names(region_colors),
        selected = names(region_colors)
      )
    ),
    mainPanel(
      leafletOutput("map", height = 700)
    )
  )
)

server <- function(input, output, session) {
  shown_areas <- reactive({
    dplyr::filter(chicago_areas, region %in% input$regions)
  })
  
  output$map <- renderLeaflet({
    areas <- shown_areas()
    
    leaflet(areas) |>
      addProviderTiles("OpenStreetMap") |>
      addPolygons(
        fillColor = ~unname(region_colors[region]),
        fillOpacity = 0.75,
        color = "white",
        weight = 1,
        label = ~paste(community_area, "—", region),
        highlightOptions = highlightOptions(
          weight = 3,
          color = "#333333",
          bringToFront = TRUE
        )
      ) |>
      addLegend(
        position = "bottomright",
        colors = unname(region_colors),
        labels = names(region_colors),
        title = "Region"
      )
  })
}

shinyApp(ui, server)
