library(shiny)
library(leaflet)
library(ggplot2)
library(dplyr)
library(sf)

# Load and prepare chicago_areas
source("scripts/community_setup.R")

# Load historical data using a project-relative path
historical_data <- readRDS("data/processed/merged_full.rds") |>
  mutate(
    week_start = as.Date(week_start),
    year = format(week_start, "%Y")
  )

# Match each neighborhood to its assigned region
neighborhood_region <- chicago_areas |>
  st_drop_geometry() |>
  distinct(community_area, region) |>
  arrange(community_area)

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
  ),
  
  tabPanel(
    "Historical Data",
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "history_neighborhood",
          "Neighborhood",
          choices = sort(unique(neighborhood_region$community_area))
        ),
        selectInput(
          "history_year",
          "Year",
          choices = sort(unique(historical_data$year), decreasing = TRUE)
        ),
        selectInput(
          "history_measure",
          "Measure to plot",
          choices = c(
            "Total tests" = "total_tests",
            "Positive tests" = "positive_tests",
            "Positivity rate" = "positivity_rate",
            "Average temperature" = "avg_temp",
            "Total precipitation" = "total_precip",
            "Average humidity" = "avg_humidity"
          ),
          selected = "total_tests"
        )
      ),
      mainPanel(
        p(
          "Historical values are reported at the region level. ",
          "Neighborhoods within the same region share the same historical data."
        ),
        h4(textOutput("history_region_label")),
        plotOutput("history_plot", height = 400),
        h4("Weekly data"),
        tableOutput("history_table")
      )
    )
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
  
  # Zoom to the selected neighborhood with some padding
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
  
  # Find the region for the selected neighborhood
  selected_history_region <- reactive({
    req(input$history_neighborhood)
    
    neighborhood_region |>
      filter(community_area == input$history_neighborhood) |>
      pull(region) |>
      unique()
  })
  
  # Historical rows for the selected neighborhood's region and year
  history_filtered <- reactive({
    selected_region <- selected_history_region()
    
    historical_data |>
      filter(
        region %in% selected_region,
        year == input$history_year
      ) |>
      arrange(week_start)
  })
  
  output$history_region_label <- renderText({
    paste("Region:", selected_history_region())
  })
  
  output$history_plot <- renderPlot({
    data <- history_filtered()
    req(nrow(data) > 0)
    
    measure <- input$history_measure
    req(measure %in% names(data))
    
    ggplot(data, aes(
      x = week_start,
      y = .data[[measure]]
    )) +
      geom_line(color = "#2c7fb8", linewidth = 1) +
      geom_point(color = "#2c7fb8", size = 1.5) +
      labs(
        title = input$history_measure,
        x = "Week",
        y = input$history_measure
      ) +
      theme_minimal()
  })
  
  output$history_table <- renderTable({
    history_filtered() |>
      select(
        week_start,
        total_tests,
        positive_tests,
        positivity_rate,
        avg_temp,
        total_precip,
        avg_humidity,
        days
      )
  })
}

shinyApp(ui, server)