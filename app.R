library(shiny)
library(bslib)
library(leaflet)
library(leaflet.extras)
library(ggplot2)
library(dplyr)
library(sf)
library(plotly)
library(scales)
library(lubridate)
library(rsconnect)

# Load and prepare chicago_areas
source("scripts/community_setup.R")

# Load historical data using project-relative path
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

# Labels for historical plot page
measure_labels <- c(
  total_tests = "Total tests",
  positive_tests = "Positive tests",
  positivity_rate = "Positivity rate",
  avg_temp = "Average temperature",
  total_precip = "Total precipitation",
  avg_humidity = "Average humidity"
)

# load ML model
model_bundle <- readRDS(
  "model_work/models/logit_elevated_15_bundle.rds"
)

source("scripts/predict_wnv_week.R")


ui <- navbarPage(
  title = "West Nile Risk in Chicago Neighborhoods",
  
  theme = bs_theme(
    version = 5,
    primary   = "#8FB8DE",
    secondary = "#4776A8",
    danger    = "#315A7D",
    warning   = "#D9A441",
    info      = "#C46B54",
    success   = "#64B5F6"
  ),
  
  header = tags$head(
    tags$style(HTML("
      .history-summary .value-box-title {
        font-size: 0.8rem;
      }

      .history-summary .value-box-value {
        font-size: 1.3rem !important;
      }

      .sidebar-section {
        padding: 14px;
        margin-bottom: 16px;
        border: 1px solid #d9e0e7;
        border-radius: 8px;
        background: #ffffff;
      }

      .sidebar-section h4 {
        margin-top: 0;
        margin-bottom: 14px;
      }

      .sidebar-section-title {
  font-size: 1.2rem;
}
      .prediction-result {
        margin-top: 14px;
        padding: 12px;
        border-radius: 8px;
        font-weight: 600;
      }

      .prediction-low {
        color: #155724;
        background: #d4edda;
        border: 1px solid #c3e6cb;
      }

      .prediction-elevated {
        color: #721c24;
        background: #f8d7da;
        border: 1px solid #f5c6cb;
      }
      
      .predictor-card {
  margin-bottom: 1rem;
  border: 1px solid #d9e0e7;
}

.predictor-spatial .card-header {
  background-color: #e7f0fa;
  color: #315a7d;
}

.predictor-history .card-header {
  background-color: #e8f3ed;
  color: #286044;
}

.predictor-weather .card-header {
  background-color: #fff1d6;
  color: #73551c;
}

/* Add space above content in the About subtabs */
.tab-content {
  padding-top: 1rem;
}

/* Section headings slide */
.tab-pane h2,
.tab-pane h3 {
  font-size: 1.5rem;
}

/* About subtab styling */
#about_tabs .nav-link.active {
  background-color: #6F9FCB;
  border-color: #6F9FCB;
  color: #1f2933;
}

#about_tabs .nav-link:hover {
  border-color: #6F9FCB;
}

/* About subtab labels */
#about_tabs .nav-link {
  color: #4776A8;
}

#about_tabs .nav-link.active {
  color: #315A7D;
}

/* Data-source links inside the About tabset */
#about_tabs .tab-pane a {
  color: #315A7D;
}

#about_tabs .tab-pane a:hover {
  color: #244563;
}

/* Top navigation header */
.navbar {
  background-color: #8FB8DE !important;
}

.navbar .navbar-brand,
.navbar .nav-link {
  color: #244563 !important;
}

.navbar .nav-link:hover,
.navbar .nav-link.active {
  color: #16324F !important;
}

/* Darker text in the top navigation header */
.navbar .navbar-brand,
.navbar .navbar-nav .nav-link {
  color: #244563 !important;
  opacity: 1 !important;
}

.navbar .navbar-nav .nav-link:hover,
.navbar .navbar-nav .nav-link.active {
  color: #16324F !important;
}
    "))
    
  ),
  
  tabPanel(
    "Map",
    sidebarLayout(
      sidebarPanel(
        width = 4,
        
        div(
          class = "sidebar-section",
          h4("Navigation", class = "sidebar-section-title"),
          checkboxGroupInput(
            "regions",
            "Filter by region",
            choices = names(region_colors),
            selected = names(region_colors)
          ),
          selectInput(
            "neighborhood",
            "Zoom to neighborhood",
            choices = c("Select a neighborhood..." = ""),
            selected = ""
          )
        ),
        
        div(
          class = "sidebar-section",
          h4("Prediction", class = "sidebar-section-title"),
          selectInput(
            "prediction_region",
            "Region",
            choices = names(region_colors),
            selected = names(region_colors)[1]
          ),
          dateInput(
            "prediction_date",
            "Date (May–September)",
            value = as.Date("2025-08-03"),
            format = "yyyy-mm-dd"
          ),
          actionButton("run_prediction", "Run prediction"),
          uiOutput("prediction_result")
        )
      ),
      
      mainPanel(
        width = 8,
        leafletOutput("map", height = 700)
      )
    )
  ),
  
  tabPanel(
    "Annual Trends",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          "annual_measure",
          "Variable",
          choices = stats::setNames(
            names(measure_labels),
            unname(measure_labels)
          ),
          selected = "total_tests"
        )
      ),
      mainPanel(
        width = 9,
        h2("Annual Trends over Time (2007–2025)"),
        p("Select a variable to view its annual trend across all regions."),
        plotlyOutput("annual_plot", height = 500)
      )
    )
  ),
  
  tabPanel(
    "Historical Data",
    sidebarLayout(
      sidebarPanel(
        width = 3,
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
          "Historical Variable",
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
        width = 9,
        h2("Historical Data by Region"),
        p(
          "Explore weekly mosquito testing and environmental data over time. ",
          "Select a neighborhood to view the historical data for its region. ",
          "Neighborhoods within the same region share the same historical values."
        ),
        layout_columns(
          class = "history-summary",
          fill = FALSE,
          col_widths = c(3, 2, 2, 2, 3),
          value_box("Region", textOutput("vb_region"), theme = "primary"),
          value_box("Total tests", textOutput("vb_tests"), theme = "secondary"),
          value_box("Positive tests", textOutput("vb_pos"), theme = "danger"),
          value_box("Avg positivity", textOutput("vb_rate"), theme = "warning"),
          value_box("Avg temperature", textOutput("vb_temp"), theme = "info")
        ),
        h4(textOutput("history_region_label")),
        plotlyOutput("history_plot", height = 400),
        h4("Weekly data"),
        tableOutput("history_table")
      )
    )
  ),
  
  tabPanel(
    "Project Info",
    tabsetPanel(
      tabPanel(
        "About the Dashboard",
        fluidPage(
          p(
            "This dashboard explores historical West Nile virus (WNV) mosquito ",
            "surveillance and weather data in Chicago, and provides model-based ",
            "estimates of elevated mosquito-pool positivity."
          ),
          
          h3("How to use the dashboard"),
          tags$ul(
            tags$li(
              tags$strong("Map: "),
              "Filter by region, select a community area to zoom in, and use ",
              "the Prediction section to estimate elevated positivity for a ",
              "selected region and date."
            ),
            tags$li(
              tags$strong("Annual Trends: "),
              "Choose a variable to explore its annual trend."
            ),
            tags$li(
              tags$strong("Historical Data: "),
              "Select a community area and year to explore weekly data for its ",
              "assigned region. Community areas in the same region share the ",
              "same historical values."
            )
          ),
          
          h3("Data and geographic areas"),
          p(
            "The analysis combines Chicago mosquito surveillance data with ",
            "weather data summarized by week. Community areas are grouped into ",
            "five broader regions because neighborhood-level weekly surveillance ",
            "data are limited."
          ),
          p(
            "The historical data cover 2007–2025. Surveillance is seasonal, ",
            "so data and model predictions are not available for every date."
          ),
          
          h3("Data sources"),
          tags$ul(
            tags$li(
              tags$a(
                "Chicago West Nile Virus mosquito surveillance data",
                href = "https://data.cityofchicago.org/d/jqe8-8r6s",
                target = "_blank"
              )
            ),
            tags$li(
              tags$a(
                "Open-Meteo Historical Weather API",
                href = "https://open-meteo.com/en/docs/historical-weather-api",
                target = "_blank"
              )
            ),
            tags$li(
              tags$a(
                "Chicago community-area boundaries",
                href = paste0(
                  "https://data.cityofchicago.org/",
                  "Facilities-Geographic-Boundaries/",
                  "Boundaries-Community-Areas-Map/cauq-8yn6"
                ),
                target = "_blank"
              )
            )
          )
        )
      ),
      
      tabPanel(
        "Forecast Model",
        fluidPage(
          h2("Understanding the Model"),
          p(
            "Our logistic regression model estimates the probability of elevated ",
            "WNV positivity among mosquito pools in a given region and week. ",
            "Predictors account for spatial differences, seasonal trends, recent ",
            "weather conditions, and historical WNV activity."
          ),
          
          layout_columns(
            col_widths = c(6, 6),
            
            # Left column: two separate cards
            div(
              card(
                class = "predictor-card predictor-spatial",
                card_header("Spatial and Seasonal Predictors"),
                card_body(
                  p(
                    tags$strong("Geographic Region (region)"),
                    " Chicago's community areas were grouped into five regions ",
                    "to capture spatial differences in environmental conditions, ",
                    "mosquito habitats, and WNV activity."
                  ),
                  p(
                    tags$strong("Week of Year (week_of_year)"),
                    " The calendar week number accounts for the seasonal nature ",
                    "of WNV transmission."
                  ),
                  p(
                    tags$strong("Squared Week of Year (week_of_year²)"),
                    " This term captures nonlinear seasonal trends, such as a ",
                    "gradual increase, peak, and decline in WNV activity."
                  )
                )
              ),
              
              card(
                class = "predictor-card predictor-history",
                card_header("Historical Surveillance Predictor"),
                card_body(
                  p(
                    tags$strong(
                      "Previous Season Positivity (prev_season_positivity)"
                    ),
                    " The proportion of mosquito pools testing positive in the ",
                    "same region during the previous surveillance season. This ",
                    "captures persistent regional differences without using ",
                    "current-season outcomes."
                  )
                )
              )
            ),
            
            # Right column: weather card
            card(
              class = "predictor-card predictor-weather",
              card_header("Weather Predictors"),
              card_body(
                p(
                  "Daily weather data from Open-Meteo were aggregated into ",
                  "weekly regional measurements. Lagged predictors represent ",
                  "weather from prior weeks."
                ),
                p(
                  tags$strong("Precipitation — One-Week Lag (precip_lag1)"),
                  " Previous week's total precipitation, which may influence ",
                  "standing water and mosquito breeding habitats."
                ),
                p(
                  tags$strong("Precipitation — Two-Week Lag (precip_lag2)"),
                  " Precipitation from two weeks earlier, representing possible ",
                  "longer-term effects on mosquito development."
                ),
                p(
                  tags$strong("Relative Humidity — One-Week Lag (humidity_lag1)"),
                  " Previous week's average relative humidity, which can affect ",
                  "mosquito survival and activity."
                ),
                p(
                  tags$strong("Temperature — One-Week Lag (temp_lag1)"),
                  " Previous week's average temperature, which can affect ",
                  "mosquito development, feeding, and viral replication."
                )
              )
            )
          ),
          
          h3("Interpreting the Forecast"),
          tags$ul(
            tags$li(
              tags$strong("Elevated positivity: "),
              "At least 15% of tested mosquito pools are WNV-positive."
            ),
            tags$li(
              tags$strong("Elevated classification: "),
              "The model's predicted probability of elevated positivity is ",
              "at least 40%."
            )
          ),
          p(
            tags$strong("Disclaimer: "),
            "These thresholds are specific to this project and are not official public ",
            "health alert thresholds. Predictions describe mosquito-pool positivity, ",
            "not individual human infection risk. For dates after 2025, the model uses ",
            "2025 predictor data as the latest available values. These predictions are ",
            "extrapolations and may be less reliable."
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  shown_areas <- reactive({
    dplyr::filter(chicago_areas, region %in% input$regions)
  })
  
  # Update neighborhood choices when selected regions change
  observe({
    available_neighborhoods <- chicago_areas |>
      dplyr::filter(region %in% input$regions) |>
      dplyr::pull(community_area) |>
      unique() |>
      sort()
    
    current <- isolate(input$neighborhood)
    
    selected <- if (!is.null(current) && current %in% available_neighborhoods) {
      current
    } else {
      ""
    }
    
    updateSelectInput(
      session,
      "neighborhood",
      choices = c(
        "Select a neighborhood..." = "",
        stats::setNames(available_neighborhoods, available_neighborhoods)
      ),
      selected = selected
    )
  })
  
  output$map <- renderLeaflet({
    areas <- shown_areas()
    
    map <- leaflet(areas) |>
      addProviderTiles("OpenStreetMap") |>
      leaflet.extras::addResetMapButton() |>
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
    
    # Overlay selected neighborhood with red outline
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
    
    # Increase padding value for a wider view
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
  
  # Prediction logic
  prediction_result <- eventReactive(input$run_prediction, {
    req(input$prediction_region, input$prediction_date)
    
    selected_date <- as.Date(input$prediction_date)
    selected_month <- lubridate::month(selected_date)
    
    validate(
      need(
        selected_month >= 5 && selected_month <= 9,
        "Choose a date between May and September."
      )
    )
    
    tryCatch(
      predict_wnv_week(
        region_name = input$prediction_region,
        target_date = selected_date,
        model_bundle = model_bundle
      ),
      error = function(e) {
        showNotification(
          conditionMessage(e),
          type = "error",
          duration = 8
        )
        NULL
      }
    )
  })
  
  output$prediction_result <- renderUI({
    result <- prediction_result()
    req(!is.null(result))
    
    result_class <- if (result$predicted_class[1] == "Elevated") {
      "prediction-elevated"
    } else {
      "prediction-low"
    }
    
    div(
      class = paste("prediction-result", result_class),
      p(
        paste0(
          "Week of ",
          format(result$week_start[1], "%Y-%m-%d")
        )
      ),
      p(
        paste0(
          "Elevated mosquito positivity: ",
          scales::percent(
            result$predicted_probability[1],
            accuracy = 0.1
          )
        )
      ),
      p(paste("Class:", result$predicted_class[1]))
    )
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
  
  output$vb_region <- renderText(selected_history_region()[1])
  
  output$vb_tests <- renderText({
    format(sum(history_filtered()$total_tests, na.rm = TRUE), big.mark = ",")
  })
  
  output$vb_pos <- renderText({
    format(sum(history_filtered()$positive_tests, na.rm = TRUE), big.mark = ",")
  })
  
  output$vb_rate <- renderText({
    d <- history_filtered()
    total <- sum(d$total_tests, na.rm = TRUE)
    req(total > 0)
    scales::percent(sum(d$positive_tests, na.rm = TRUE) / total, accuracy = 0.1)
  })
  
  output$vb_temp <- renderText({
    paste0(round(mean(history_filtered()$avg_temp, na.rm = TRUE), 1), "°")
  })
  
  
  output$history_region_label <- renderText({
    paste("Region:", selected_history_region())
  })
  
  output$history_plot <- renderPlotly({
    data <- history_filtered()
    req(nrow(data) > 0)
    
    measure <- input$history_measure
    label <- unname(measure_labels[[measure]])
    
    # Ensure values are numeric and rows are in date order
    data <- data |>
      mutate(value = as.numeric(.data[[measure]])) |>
      arrange(week_start)
    
    plot_ly(
      data,
      x = ~week_start,
      y = ~value,
      type = "scatter",
      mode = "lines+markers",
      text = ~paste0(
        "Week: ", week_start,
        "<br>", label, ": ", signif(value, 4)
      ),
      hoverinfo = "text",
      line = list(color = "#2c7fb8", width = 2),
      marker = list(color = "#2c7fb8", size = 6)
    ) |>
      layout(
        title = paste(label, "—", input$history_year),
        xaxis = list(title = "Week"),
        yaxis = list(title = label)
      )
  })
  
  output$annual_plot <- renderPlotly({
    measure <- input$annual_measure
    req(measure %in% names(historical_data))
    
    label <- unname(measure_labels[[measure]])
    
    annual_data <- historical_data |>
      mutate(
        plot_year = as.integer(format(week_start, "%Y")),
        plot_value = suppressWarnings(
          as.numeric(as.character(.data[[measure]]))
        )
      ) |>
      filter(!is.na(plot_year), !is.na(plot_value)) |>
      group_by(plot_year) |>
      summarise(
        value = mean(plot_value, na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(plot_year)
    
    validate(
      need(nrow(annual_data) > 0, paste("No data available for", label))
    )
    
    plotly::plot_ly(
      data = annual_data,
      x = ~plot_year,
      y = ~value,
      type = "scatter",
      mode = "lines+markers",
      text = ~paste0(
        "Year: ", plot_year,
        "<br>", label, ": ", signif(value, 4)
      ),
      hoverinfo = "text",
      line = list(color = "#2c7fb8", width = 2),
      marker = list(size = 6)
    ) |>
      plotly::layout(
        title = paste(label, "by Year"),
        xaxis = list(title = "Year"),
        yaxis = list(title = label)
      )
  })
  
  output$history_table <- renderTable({
    history_filtered() |>
      arrange(week_start) |>
      mutate(week_start = format(week_start, "%Y-%m-%d")) |>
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
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
}

shinyApp(ui, server)

# rsconnect::deployApp()
