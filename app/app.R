# England Fuel Poverty & Winter Mortality Dashboard
# Run with shiny::runApp("app") from the repository root. Shiny sources
# app/R/*.R and serves app/www/ automatically.

library(shiny)
library(shinyjs)
library(leaflet)
library(sf)
library(dplyr)
library(ggplot2)


# Data (loaded once, shared by every session) -----------------------------

fp <- load_fuel_poverty("data/fuel_poverty")
wmi <- wmi_long(read.csv("data/wmi_2012_2020.csv", check.names = FALSE))
winter_temps <- read.csv("data/uk_winter_tmin.csv")
changes <- read.csv("data/fuel_poverty_changes.csv")
global_medians <- readRDS("data/global_medians.rds")
top_regions <- readRDS("data/top_regions.rds")

shapes <- st_read("data/boundaries/LAD_DEC_2022_UK_BGC_V2.shp", quiet = TRUE) %>%
  st_transform(4326)
centroids <- data.frame(
  Area_Codes = shapes$LAD22CD,
  st_coordinates(st_centroid(st_geometry(shapes)))
)

# One colour scale per measure across all years
fp_palette <- colorBin("YlGn", domain = NULL, bins = scale_breaks(fp$proportion), na.color = "#808080")
wmi_palette <- colorBin("PuBu", domain = NULL, bins = scale_breaks(wmi$wmi), na.color = "#808080")

LIHC_LAST_YEAR <- 2018


# Icons -------------------------------------------------------------------

# Arrows showing large year-on-year changes in the fuel poverty rate
arrow_icon <- function(file, size) {
  makeIcon(iconUrl = file.path("icons", file), iconWidth = size, iconHeight = size,
           iconAnchorX = size / 2, iconAnchorY = size / 2)
}
icons <- list(
  small_up = arrow_icon("small-up-arrow.png", 20),
  medium_up = arrow_icon("medium-up-arrow.png", 30),
  large_up = arrow_icon("large-up-arrow.png", 40),
  small_down = arrow_icon("small-down-arrow.png", 20),
  medium_down = arrow_icon("medium-down-arrow.png", 30),
  large_down = arrow_icon("large-down-arrow.png", 40)
)

highlight <- highlightOptions(weight = 2, color = "#666", fillOpacity = 0.9, bringToFront = TRUE)


# UI ----------------------------------------------------------------------

ui <- fluidPage(
  useShinyjs(),
  titlePanel("England Fuel Poverty & Winter Mortality Dashboard"),

  tags$head(
    tags$style(HTML("
      .thermometer-icon { width: 30px; height: 30px; margin-right: 10px; vertical-align: middle; }
      .bold-temp { font-weight: bold; font-size: 1.5em; }
      .caveat { color: #8a6d3b; font-size: 0.9em; margin-top: 8px; }
    "))
  ),

  fluidRow(
    column(5,
           wellPanel(
             sliderInput("year", "Select Year:", min(fp$Year), max(fp$Year), min(fp$Year), sep = "", step = 1),
             radioButtons("view_mode", "Select View:",
                          c("Fuel Poverty" = "fuel",
                            "Winter Mortality" = "mortality",
                            "Combined Analysis" = "bivariate")),
             textOutput("view_explanation"),
             conditionalPanel(
               condition = "input.view_mode == 'fuel'",
               checkboxInput("show_changes", "Show Year-on-Year Changes", FALSE)
             ),
             htmlOutput("caveat")
           ),

           wellPanel(
             h4("Summary Statistics"),
             verbatimTextOutput("summary_stats")
           ),

           conditionalPanel(
             condition = "input.view_mode != 'bivariate'",
             wellPanel(
               h4("Predictive Analysis"),
               textOutput("selected_region_name"),
               selectInput("predict_type", "Predict:",
                           choices = c("Winter Mortality", "Fuel Poverty"),
                           selected = "Winter Mortality"),
               conditionalPanel(
                 condition = "input.predict_type == 'Fuel Poverty'",
                 selectInput("predict_metric", "Metric:",
                             choices = c("Rate (%)" = "proportion",
                                         "Fuel-poor households" = "fuel_poor"))
               ),
               actionButton("run_prediction", "Run Prediction", class = "btn-primary"),
               tags$div(style = "margin-top: 15px"),
               plotOutput("prediction_plot", height = "300px"),
               verbatimTextOutput("prediction_summary"),
               div(class = "caveat",
                   "Straight-line trend for illustration only. The shaded band is a 95% prediction interval. ",
                   "Fuel poverty for 2012-2018 uses a converted measure, so trends across 2018-2019 are not like-for-like.")
             )
           ),

           conditionalPanel(
             condition = "input.view_mode == 'bivariate'",
             wellPanel(
               plotOutput("bivariate_legend", height = "150px", width = "150px")
             ),
             wellPanel(
               h4("Most Affected Regions (2012-2020)",
                  style = "overflow-x: auto; font-size: 10px; margin-bottom: 10px; font-weight: 600;"),
               div(
                 style = "background-color: white; border-radius: 8px; padding: 12px;",
                 tableOutput("fixed_rankings")
               )
             )
           ),

           conditionalPanel(
             condition = "input.view_mode == 'mortality'",
             wellPanel(
               textOutput("selected_area"),
               plotOutput("mortality_trend", height = "200px")
             )
           )
    ),

    column(7,
           leafletOutput("map", height = "700px"),
           conditionalPanel(
             condition = "input.view_mode == 'bivariate'",
             wellPanel(
               h4(textOutput("selected_region_title")),
               plotOutput("temporal_bivariate", height = "150px")
             )
           ),
           absolutePanel(
             top = 10, right = 25,
             style = "background-color: rgba(255,255,255,0.8); padding: 10px; border-radius: 5px;",
             h3("Winter minimum temperature", style = "font-size: 15px; margin-top: 0;"),
             div(style = "font-size: 11px;", "UK mean of daily minimums, Dec-Feb"),
             div(
               style = "display: flex; align-items: center; justify-content: center;",
               img(src = "icons/Thermometer.png", class = "thermometer-icon"),
               textOutput("min_temp_display") %>% tagAppendAttributes(class = "bold-temp")
             )
           )
    )
  )
)


# Server ------------------------------------------------------------------

server <- function(input, output, session) {

  selected_region <- reactiveVal(NULL)
  prediction_results <- reactiveVal(NULL)

  fp_year <- reactive(fp[fp$Year == input$year, ])
  wmi_year <- reactive(wmi[wmi$Year == input$year, ])

  region_name <- function(code) shapes$LAD22NM[shapes$LAD22CD == code]

  # Only offer years that have data for the chosen view
  observeEvent(input$view_mode, {
    years <- view_years(input$view_mode, fp, wmi)
    updateSliderInput(session, "year", min = min(years), max = max(years),
                      value = min(max(years), max(min(years), input$year)))
    updateSelectInput(session, "predict_type",
                      selected = if (input$view_mode == "fuel") "Fuel Poverty" else "Winter Mortality")
    prediction_results(NULL)
  })

  observeEvent(input$map_shape_click, {
    selected_region(input$map_shape_click$id)
  })

  observe({
    toggleState("run_prediction", condition = !is.null(selected_region()))
  })

  # Prediction ------------------------------------------------------------

  observeEvent(input$run_prediction, {
    req(selected_region())
    measure <- if (input$predict_type == "Fuel Poverty") input$predict_metric else "wmi"
    tryCatch({
      series <- region_series(fp, wmi, selected_region(), measure)
      prediction_results(list(series = series, result = trend_forecast(series), measure = measure))
    }, error = function(e) {
      showNotification(paste("Error running prediction:", e$message), type = "error")
    })
  })

  output$selected_region_name <- renderText({
    if (is.null(selected_region())) "No region selected - click a region on the map"
    else paste("Selected Region:", region_name(selected_region()))
  })

  output$prediction_plot <- renderPlot({
    req(prediction_results())
    p <- prediction_results()
    y_label <- switch(p$measure,
                      wmi = "Winter Mortality Index",
                      proportion = "Fuel poverty rate (%)",
                      fuel_poor = "Fuel-poor households")
    ggplot() +
      geom_ribbon(data = p$result$forecast, aes(x = Year, ymin = lower, ymax = upper),
                  fill = "red", alpha = 0.2) +
      geom_line(data = p$result$forecast, aes(x = Year, y = fit), colour = "red", linetype = "dashed") +
      geom_point(data = p$series, aes(x = Year, y = value), colour = "blue", na.rm = TRUE) +
      geom_smooth(data = p$series, aes(x = Year, y = value), method = "lm", formula = y ~ x,
                  se = FALSE, colour = "blue", na.rm = TRUE) +
      labs(title = paste("Trend for", region_name(selected_region())), x = "Year", y = y_label) +
      theme_minimal()
  })

  output$prediction_summary <- renderText({
    req(prediction_results())
    s <- summary(prediction_results()$result$model)
    paste0(
      "R-squared: ", round(s$r.squared, 3), "\n",
      "Slope p-value: ", format.pval(s$coefficients["Year", 4], digits = 3), "\n",
      "Years used: ", length(s$residuals)
    )
  })

  # Text and summaries ----------------------------------------------------

  output$min_temp_display <- renderText({
    temp <- winter_temps$Min_Temp[winter_temps$Year == input$year]
    if (length(temp) == 0) "n/a" else paste(temp, "°C")
  })

  output$view_explanation <- renderText({
    switch(input$view_mode,
           "fuel" = "Share of households that are fuel poor: low income and living in a home with energy efficiency rating D or below (the LILEE measure).",
           "mortality" = "Winter Mortality Index (WMI): how many more deaths there were in winter (Dec-Mar) than the average of the surrounding non-winter months, as a percentage. A winter is labelled by the year it starts.",
           "bivariate" = "Areas split at the 2012-2020 median of each measure. Dark teal = above the median on both. This shows where the two coincide, not that one causes the other."
    )
  })

  output$caveat <- renderUI({
    if (input$view_mode != "mortality" && input$year <= LIHC_LAST_YEAR) {
      div(class = "caveat",
          "2012-2018 fuel poverty figures are older LIHC estimates scaled to the national LILEE total. ",
          "The pattern between areas is still the LIHC pattern.")
    }
  })

  output$summary_stats <- renderText({
    if (input$view_mode == "fuel") {
      d <- fp_year()
      paste0("England fuel poverty rate: ", round(england_rate(d), 1), "%\n",
             "Fuel-poor households: ", format(sum(d$fuel_poor), big.mark = ","))
    } else if (input$view_mode == "mortality") {
      d <- wmi_year()
      paste0("Median local authority WMI: ", round(median(d$wmi, na.rm = TRUE), 1), "\n",
             "Areas with no index shown by ONS: ", sum(is.na(d$wmi)))
    } else {
      "Click an area to see its pattern over time"
    }
  })

  output$fixed_rankings <- renderTable({
    data.frame(
      Region = top_regions$Area_Name,
      `High Risk Years` = top_regions$High_High_Count,
      `Avg WMI` = round(top_regions$Avg_Mortality, 1),
      `Avg FP%` = paste0(round(top_regions$Avg_Fuel_Poverty, 1), "%"),
      check.names = FALSE
    )
  }, align = "lccc", width = "auto", striped = TRUE, hover = TRUE, spacing = "m")

  # Bivariate -------------------------------------------------------------

  output$bivariate_legend <- renderPlot({
    legend_data <- expand.grid(fp_high = 0:1, mortality_high = 0:1)
    legend_data$fill <- bivariate_colour(legend_data$mortality_high, legend_data$fp_high, 0.5, 0.5)
    ggplot(legend_data, aes(x = fp_high, y = mortality_high, fill = fill)) +
      geom_tile() +
      scale_fill_identity() +
      coord_fixed() +
      theme_minimal() +
      theme(axis.text = element_blank(), panel.grid = element_blank(),
            plot.title = element_text(hjust = 0.5, size = 12)) +
      labs(title = "Bivariate Legend", x = "Fuel Poverty →", y = "Winter Mortality →")
  })

  output$selected_region_title <- renderText({
    req(selected_region())
    paste("Historical Bivariate Pattern for", region_name(selected_region()))
  })

  output$temporal_bivariate <- renderPlot({
    req(selected_region())
    hist_data <- merge(fp[fp$Area_Code == selected_region(), c("Year", "proportion")],
                       wmi[wmi$Area_Code == selected_region(), c("Year", "wmi")])
    hist_data$fill <- bivariate_colour(hist_data$wmi, hist_data$proportion,
                                       global_medians$mortality_median, global_medians$fuel_poverty_median)
    ggplot(hist_data, aes(x = 1, y = 1, fill = fill)) +
      facet_wrap(~Year, nrow = 1) +
      geom_tile() +
      scale_fill_identity(na.value = "white") +
      theme_void() +
      theme(strip.text = element_text(size = 8), panel.spacing = unit(2, "points"))
  })

  # Mortality trend -------------------------------------------------------

  output$selected_area <- renderText({
    req(selected_region())
    paste("Selected Area:", region_name(selected_region()))
  })

  output$mortality_trend <- renderPlot({
    req(selected_region())
    plot_data <- wmi[wmi$Area_Code == selected_region(), ]
    ggplot(plot_data, aes(x = Year, y = wmi)) +
      geom_ribbon(aes(ymin = lower, ymax = upper), fill = "gray80", alpha = 0.5, na.rm = TRUE) +
      geom_line(colour = "blue", linewidth = 1, na.rm = TRUE) +
      geom_point(colour = "blue", size = 3, na.rm = TRUE) +
      theme_minimal() +
      labs(title = "Winter Mortality Index Over Time", y = "Winter Mortality Index",
           caption = "Grey band: 95% confidence interval. Gaps: ONS did not show an index.")
  })

  # Map -------------------------------------------------------------------

  output$map <- renderLeaflet({
    leaflet() %>% addTiles() %>% setView(-2, 54, 6)
  })

  observe({
    map <- leafletProxy("map") %>% clearShapes() %>% clearMarkers() %>% clearControls()

    if (input$view_mode == "fuel") {
      mapped <- left_join(shapes, fp_year(), by = c("LAD22CD" = "Area_Code"))
      map %>%
        addPolygons(
          data = mapped, layerId = ~LAD22CD,
          fillColor = ~fp_palette(proportion), fillOpacity = 0.7, weight = 1, color = "#444444",
          label = ~lapply(sprintf("<strong>%s</strong><br/>Fuel poverty rate: %s<br/>Fuel-poor households: %s",
                                  LAD22NM,
                                  ifelse(is.na(proportion), "no data", paste0(round(proportion, 1), "%")),
                                  ifelse(is.na(fuel_poor), "no data", format(fuel_poor, big.mark = ","))), HTML),
          highlightOptions = highlight
        ) %>%
        addLegend("bottomright", pal = fp_palette, values = fp$proportion,
                  title = "Fuel Poverty Rate (%)", opacity = 0.7)

      if (input$show_changes) {
        arrows <- changes[changes$Year == input$year, ] %>%
          left_join(centroids, by = "Area_Codes") %>%
          mutate(icon_type = case_when(
            Percent_Change > 35 ~ "large_up",
            Percent_Change > 25 ~ "medium_up",
            Percent_Change > 20 ~ "small_up",
            Percent_Change < -35 ~ "large_down",
            Percent_Change < -25 ~ "medium_down",
            Percent_Change < -20 ~ "small_down"
          )) %>%
          filter(!is.na(icon_type))
        for (type in unique(arrows$icon_type)) {
          map %>% addMarkers(data = arrows[arrows$icon_type == type, ], lng = ~X, lat = ~Y,
                             icon = icons[[type]], label = ~sprintf("Change: %+.1f%%", Percent_Change))
        }
      }

    } else if (input$view_mode == "mortality") {
      mapped <- left_join(shapes, wmi_year(), by = c("LAD22CD" = "Area_Code"))
      map %>%
        addPolygons(
          data = mapped, layerId = ~LAD22CD,
          fillColor = ~wmi_palette(wmi), fillOpacity = 0.7, weight = 1, color = "#444444",
          label = ~lapply(sprintf("<strong>%s</strong><br/>Winter Mortality Index: %s",
                                  LAD22NM, ifelse(is.na(wmi), "not shown by ONS", round(wmi, 1))), HTML),
          highlightOptions = highlight
        ) %>%
        addLegend("bottomright", pal = wmi_palette, values = wmi$wmi,
                  title = "Winter Mortality Index", opacity = 0.7)

    } else {
      combined <- merge(fp_year()[c("Area_Code", "proportion")], wmi_year()[c("Area_Code", "wmi")])
      combined$fill <- bivariate_colour(combined$wmi, combined$proportion,
                                        global_medians$mortality_median, global_medians$fuel_poverty_median)
      mapped <- left_join(shapes, combined, by = c("LAD22CD" = "Area_Code"))
      map %>%
        addPolygons(
          data = mapped, layerId = ~LAD22CD,
          fillColor = ~fill, fillOpacity = 0.7, weight = 1, color = "#444444",
          label = ~lapply(ifelse(is.na(fill),
                                 sprintf("<b>%s</b><br/>No data available", LAD22NM),
                                 sprintf("<b>%s</b><br/>Winter Mortality Index: %.1f<br/>Fuel Poverty: %.1f%%",
                                         LAD22NM, wmi, proportion)), HTML),
          highlightOptions = highlight
        )
    }
  })
}

shinyApp(ui = ui, server = server)
