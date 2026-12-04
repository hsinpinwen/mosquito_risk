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

ui <- navbarPage(
  title = "Chicago Community Regions",
  
  tabPanel(
    "Map",
    sidebarLayout(
      sidebarPanel(
        checkboxGroupInput(
          "regions",
          "Show regions",
          choices = names(region_colors),
          selected = names(region_colors)
        ),
        selectInput(
          "neighborhood",
          "Zoom to neighborhood",
          choices = c(
            "Select a neighborhood..." = "",
            setNames(
              sort(unique(chicago_areas$community_area)),
              sort(unique(chicago_areas$community_area))
            )
          ),
          selected = ""
        )
      ),
      mainPanel(
        leafletOutput("map", height = 700)
      )
    )
  ),
  
  tabPanel(
    "Plots",
    h3("Plots"),
    p("Plots will go here.")
  )
)

server <- function(input, output, session) {
  shown_areas <- reactive({
    dplyr::filter(chicago_areas, region %in% input$regions)
  })
  
  output$map <- renderLeaflet({
    areas <- shown_areas()
    
    map <- leaflet(areas) |>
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
    
    # Overlay the selected neighborhood with a red outline
    if (!is.null(input$neighborhood) && input$neighborhood != "") {
      selected_area <- dplyr::filter(
        chicago_areas,
        community_area == input$neighborhood
      )
      
      map <- map |>
        addPolygons(
          data = selected_area,
          fill = FALSE,
          color = "red",
          weight = 4,
          label = ~community_area
        )
    }
    
    map
  })
  
  # Zoom to the selected neighborhood with padding around it
  observeEvent(input$neighborhood, {
    req(input$neighborhood != "")
    
    selected_area <- dplyr::filter(
      chicago_areas,
      community_area == input$neighborhood
    )
    
    bounds <- sf::st_bbox(selected_area)
    
    # Increase this value for a wider view
    padding <- 1.5
    center_x <- (bounds[["xmin"]] + bounds[["xmax"]]) / 2
    center_y <- (bounds[["ymin"]] + bounds[["ymax"]]) / 2
    half_width <- (bounds[["xmax"]] - bounds[["xmin"]]) * padding / 2
    half_height <- (bounds[["ymax"]] - bounds[["ymin"]]) * padding / 2
    
    leafletProxy("map") |>
      fitBounds(
        lng1 = center_x - half_width,
        lat1 = center_y - half_height,
        lng2 = center_x + half_width,
        lat2 = center_y + half_height
      )
  })
}

shinyApp(ui, server)



# testing github push
