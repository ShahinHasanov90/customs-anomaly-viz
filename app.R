#' Customs Anomaly Visualization Dashboard
#'
#' Main Shiny application providing interactive trade anomaly analysis
#' with multi-dimensional scatter plots, time series, geographic heatmaps,
#' and entity drill-down views.

# Load required packages
library(shiny)
library(shinydashboard)
library(plotly)
library(leaflet)
library(DT)
library(dplyr)
library(ggplot2)

# Source helper modules
source("R/data_loader.R")
source("R/anomaly_engine.R")
source("R/plot_helpers.R")
source("R/geo_utils.R")
source("R/filters.R")

# --- UI ---
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = "Customs Anomaly Viz",
    titleWidth = 250
  ),

  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "tabs",

      # Filter controls
      tags$hr(),
      tags$div(
        style = "padding: 0 15px;",
        tags$h4("Filters", style = "color: #ecf0f1; margin-bottom: 10px;"),

        dateRangeInput(
          "date_range",
          label = "Date Range:",
          start = Sys.Date() - 365,
          end = Sys.Date()
        ),

        selectInput(
          "countries",
          label = "Origin Country:",
          choices = c("All" = ""),
          selected = "",
          multiple = TRUE
        ),

        selectInput(
          "hs_codes",
          label = "HS Chapter:",
          choices = c("All" = ""),
          selected = "",
          multiple = TRUE
        ),

        sliderInput(
          "risk_threshold",
          label = "Min Risk Score:",
          min = 0, max = 1,
          value = 0, step = 0.05
        )
      ),

      tags$hr(),

      # Navigation tabs
      menuItem("Trade Volume", tabName = "trade_volume", icon = icon("chart-line")),
      menuItem("Risk Scatter", tabName = "risk_scatter", icon = icon("braille")),
      menuItem("Geographic Heatmap", tabName = "geo_heatmap", icon = icon("globe")),
      menuItem("Entity Analysis", tabName = "entity_analysis", icon = icon("building")),
      menuItem("Anomaly Details", tabName = "anomaly_details", icon = icon("exclamation-triangle"))
    )
  ),

  dashboardBody(
    # Custom CSS
    tags$head(
      tags$style(HTML("
        .content-wrapper { background-color: #f7f7f7; }
        .box { border-top: 3px solid #3498db; }
        .info-box { min-height: 90px; }
        .small-box .icon { font-size: 60px; }
        .dataTables_wrapper { font-size: 13px; }
      "))
    ),

    tabItems(
      # Tab 1: Trade Volume Overview
      tabItem(
        tabName = "trade_volume",
        fluidRow(
          valueBoxOutput("total_transactions", width = 3),
          valueBoxOutput("total_value", width = 3),
          valueBoxOutput("anomaly_count", width = 3),
          valueBoxOutput("anomaly_rate", width = 3)
        ),
        fluidRow(
          box(
            title = "Trade Volume Over Time",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("timeseries_plot", height = "500px")
          )
        )
      ),

      # Tab 2: Risk Scatter Plot
      tabItem(
        tabName = "risk_scatter",
        fluidRow(
          box(
            title = "Declared Value vs. Weight (colored by Risk Score)",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("risk_scatter_plot", height = "600px")
          )
        ),
        fluidRow(
          box(
            title = "Risk Score Distribution",
            status = "info",
            width = 6,
            plotlyOutput("risk_histogram", height = "300px")
          ),
          box(
            title = "Value per KG Distribution",
            status = "info",
            width = 6,
            plotlyOutput("vpk_histogram", height = "300px")
          )
        )
      ),

      # Tab 3: Geographic Heatmap
      tabItem(
        tabName = "geo_heatmap",
        fluidRow(
          box(
            title = "Trade Volume by Country of Origin",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            leafletOutput("geo_map", height = "600px")
          )
        ),
        fluidRow(
          box(
            title = "Top Origin Countries by Trade Value",
            status = "info",
            width = 6,
            plotlyOutput("top_countries_bar", height = "350px")
          ),
          box(
            title = "Top Origin Countries by Avg Risk",
            status = "warning",
            width = 6,
            plotlyOutput("top_risk_countries_bar", height = "350px")
          )
        )
      ),

      # Tab 4: Entity Analysis
      tabItem(
        tabName = "entity_analysis",
        fluidRow(
          box(
            title = "Importer Summary",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("importer_table")
          )
        ),
        fluidRow(
          box(
            title = "Exporter Summary",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("exporter_table")
          )
        )
      ),

      # Tab 5: Anomaly Details
      tabItem(
        tabName = "anomaly_details",
        fluidRow(
          box(
            title = "Flagged Transactions",
            status = "danger",
            solidHeader = TRUE,
            width = 12,
            DTOutput("anomaly_table")
          )
        ),
        fluidRow(
          box(
            title = "Anomaly Method Breakdown",
            status = "warning",
            width = 6,
            plotlyOutput("anomaly_method_bar", height = "300px")
          ),
          box(
            title = "Anomaly Distribution by HS Chapter",
            status = "warning",
            width = 6,
            plotlyOutput("anomaly_hs_bar", height = "300px")
          )
        )
      )
    )
  )
)

# --- Server ---
server <- function(input, output, session) {

  # Load and preprocess data
  raw_data <- reactive({
    data_path <- file.path("data", "sample_trades.csv")
    if (!file.exists(data_path)) {
      stop("Sample data file not found. Expected at: ", data_path)
    }
    load_trade_csv(data_path)
  })

  processed_data <- reactive({
    req(raw_data())
    preprocess_trades(raw_data())
  })

  # Run anomaly detection on full dataset
  anomaly_data <- reactive({
    req(processed_data())
    data <- processed_data()

    data$anomaly_iqr <- detect_anomalies_iqr(data$declared_value)
    data$anomaly_zscore <- detect_anomalies_zscore(data$declared_value)

    features <- data[, c("declared_value", "weight_kg"), drop = FALSE]
    data$anomaly_dbscan <- detect_anomalies_dbscan(features, eps = 1.0, min_pts = 5L)

    data$anomaly_votes <- rowSums(
      data[, c("anomaly_iqr", "anomaly_zscore", "anomaly_dbscan")],
      na.rm = TRUE
    )
    data$is_anomaly <- data$anomaly_votes >= 2

    data
  })

  # Update filter choices when data loads
  observe({
    req(anomaly_data())
    data <- anomaly_data()

    countries <- sort(unique(data$origin_country))
    hs_chapters <- sort(unique(data$hs_chapter))
    date_min <- min(data$date, na.rm = TRUE)
    date_max <- max(data$date, na.rm = TRUE)

    updateDateRangeInput(session, "date_range",
                         start = date_min, end = date_max,
                         min = date_min, max = date_max)
    updateSelectInput(session, "countries",
                      choices = c("All" = "", countries))
    updateSelectInput(session, "hs_codes",
                      choices = c("All" = "", hs_chapters))
  })

  # Apply reactive filters
  filtered_data <- reactive({
    req(anomaly_data())

    countries <- if (is.null(input$countries) || all(input$countries == "")) {
      NULL
    } else {
      input$countries
    }

    hs_codes <- if (is.null(input$hs_codes) || all(input$hs_codes == "")) {
      NULL
    } else {
      input$hs_codes
    }

    risk_threshold <- if (input$risk_threshold == 0) NULL else input$risk_threshold

    apply_filters(
      anomaly_data(),
      date_range = input$date_range,
      countries = countries,
      hs_codes = hs_codes,
      risk_threshold = risk_threshold
    )
  })

  # --- Value Boxes ---
  output$total_transactions <- renderValueBox({
    req(filtered_data())
    valueBox(
      format(nrow(filtered_data()), big.mark = ","),
      "Total Transactions",
      icon = icon("file-invoice"),
      color = "blue"
    )
  })

  output$total_value <- renderValueBox({
    req(filtered_data())
    total <- sum(filtered_data()$declared_value, na.rm = TRUE)
    valueBox(
      paste0("$", format(round(total), big.mark = ",")),
      "Total Declared Value",
      icon = icon("dollar-sign"),
      color = "green"
    )
  })

  output$anomaly_count <- renderValueBox({
    req(filtered_data())
    n_anomalies <- sum(filtered_data()$is_anomaly, na.rm = TRUE)
    valueBox(
      format(n_anomalies, big.mark = ","),
      "Anomalies Detected",
      icon = icon("exclamation-triangle"),
      color = "red"
    )
  })

  output$anomaly_rate <- renderValueBox({
    req(filtered_data())
    n_total <- nrow(filtered_data())
    n_anomalies <- sum(filtered_data()$is_anomaly, na.rm = TRUE)
    rate <- if (n_total > 0) round(100 * n_anomalies / n_total, 1) else 0
    valueBox(
      paste0(rate, "%"),
      "Anomaly Rate",
      icon = icon("percentage"),
      color = "yellow"
    )
  })

  # --- Tab 1: Time Series ---
  output$timeseries_plot <- renderPlotly({
    req(filtered_data())
    build_timeseries(filtered_data())
  })

  # --- Tab 2: Risk Scatter ---
  output$risk_scatter_plot <- renderPlotly({
    req(filtered_data())
    build_risk_scatter(filtered_data())
  })

  output$risk_histogram <- renderPlotly({
    req(filtered_data())
    p <- ggplot(filtered_data(), aes(x = risk_score)) +
      geom_histogram(bins = 30, fill = "#3498DB", color = "#2C3E50", alpha = 0.8) +
      trade_ggplot_theme() +
      labs(x = "Risk Score", y = "Count", title = "Risk Score Distribution")
    ggplotly(p)
  })

  output$vpk_histogram <- renderPlotly({
    req(filtered_data())
    data <- filtered_data() |> filter(!is.na(value_per_kg), is.finite(value_per_kg))
    p <- ggplot(data, aes(x = value_per_kg)) +
      geom_histogram(bins = 40, fill = "#E67E22", color = "#2C3E50", alpha = 0.8) +
      scale_x_log10() +
      trade_ggplot_theme() +
      labs(x = "Value per KG (log scale)", y = "Count", title = "Value/KG Distribution")
    ggplotly(p)
  })

  # --- Tab 3: Geographic Heatmap ---
  output$geo_map <- renderLeaflet({
    req(filtered_data())
    trade_summary <- get_country_coords_df(filtered_data())
    if (nrow(trade_summary) == 0) {
      leaflet() |> addTiles()
    } else {
      build_geo_scatter(trade_summary)
    }
  })

  output$top_countries_bar <- renderPlotly({
    req(filtered_data())
    top_countries <- filtered_data() |>
      group_by(origin_country) |>
      summarise(total_value = sum(declared_value, na.rm = TRUE), .groups = "drop") |>
      arrange(desc(total_value)) |>
      head(15)

    p <- plot_ly(top_countries, x = ~reorder(origin_country, total_value),
                 y = ~total_value, type = "bar",
                 marker = list(color = "#3498DB")) |>
      trade_plotly_theme(
        title = "Top 15 Countries by Trade Value",
        xaxis_title = "Country",
        yaxis_title = "Total Value (USD)"
      )
    p
  })

  output$top_risk_countries_bar <- renderPlotly({
    req(filtered_data())
    risk_countries <- filtered_data() |>
      group_by(origin_country) |>
      summarise(
        avg_risk = mean(risk_score, na.rm = TRUE),
        n = n(),
        .groups = "drop"
      ) |>
      filter(n >= 3) |>
      arrange(desc(avg_risk)) |>
      head(15)

    p <- plot_ly(risk_countries, x = ~reorder(origin_country, avg_risk),
                 y = ~avg_risk, type = "bar",
                 marker = list(color = "#E74C3C")) |>
      trade_plotly_theme(
        title = "Top 15 Countries by Avg Risk Score",
        xaxis_title = "Country",
        yaxis_title = "Average Risk Score"
      )
    p
  })

  # --- Tab 4: Entity Analysis ---
  output$importer_table <- renderDT({
    req(filtered_data())
    importer_summary <- filtered_data() |>
      group_by(importer) |>
      summarise(
        transactions = n(),
        total_value = sum(declared_value, na.rm = TRUE),
        avg_risk = round(mean(risk_score, na.rm = TRUE), 3),
        anomalies = sum(is_anomaly, na.rm = TRUE),
        countries = paste(unique(origin_country), collapse = ", "),
        .groups = "drop"
      ) |>
      arrange(desc(anomalies), desc(avg_risk))

    datatable(
      importer_summary,
      options = list(
        pageLength = 15,
        order = list(list(4, "desc")),
        scrollX = TRUE
      ),
      rownames = FALSE,
      filter = "top"
    ) |>
      formatCurrency("total_value", currency = "$", digits = 0) |>
      formatStyle("anomalies",
                  backgroundColor = styleInterval(c(1, 3), c("#ffffff", "#fff3cd", "#f8d7da")))
  })

  output$exporter_table <- renderDT({
    req(filtered_data())
    exporter_summary <- filtered_data() |>
      group_by(exporter) |>
      summarise(
        transactions = n(),
        total_value = sum(declared_value, na.rm = TRUE),
        avg_risk = round(mean(risk_score, na.rm = TRUE), 3),
        anomalies = sum(is_anomaly, na.rm = TRUE),
        countries = paste(unique(origin_country), collapse = ", "),
        .groups = "drop"
      ) |>
      arrange(desc(anomalies), desc(avg_risk))

    datatable(
      exporter_summary,
      options = list(
        pageLength = 15,
        order = list(list(4, "desc")),
        scrollX = TRUE
      ),
      rownames = FALSE,
      filter = "top"
    ) |>
      formatCurrency("total_value", currency = "$", digits = 0) |>
      formatStyle("anomalies",
                  backgroundColor = styleInterval(c(1, 3), c("#ffffff", "#fff3cd", "#f8d7da")))
  })

  # --- Tab 5: Anomaly Details ---
  output$anomaly_table <- renderDT({
    req(filtered_data())
    anomalies <- filtered_data() |>
      filter(is_anomaly) |>
      select(
        declaration_id, date, hs_code, origin_country, dest_country,
        declared_value, weight_kg, value_per_kg, importer, exporter,
        risk_score, anomaly_iqr, anomaly_zscore, anomaly_dbscan, anomaly_votes
      ) |>
      arrange(desc(anomaly_votes), desc(risk_score))

    datatable(
      anomalies,
      options = list(
        pageLength = 20,
        scrollX = TRUE,
        order = list(list(14, "desc"))
      ),
      rownames = FALSE,
      filter = "top"
    ) |>
      formatCurrency("declared_value", currency = "$", digits = 0) |>
      formatRound("weight_kg", digits = 1) |>
      formatRound("value_per_kg", digits = 2) |>
      formatRound("risk_score", digits = 3) |>
      formatStyle("anomaly_votes",
                  backgroundColor = styleInterval(c(1, 2), c("#fff3cd", "#f8d7da", "#dc3545")),
                  color = styleInterval(c(2), c("#000000", "#ffffff")))
  })

  output$anomaly_method_bar <- renderPlotly({
    req(filtered_data())
    methods <- data.frame(
      method = c("IQR", "Z-Score", "DBSCAN"),
      count = c(
        sum(filtered_data()$anomaly_iqr, na.rm = TRUE),
        sum(filtered_data()$anomaly_zscore, na.rm = TRUE),
        sum(filtered_data()$anomaly_dbscan, na.rm = TRUE)
      )
    )

    plot_ly(methods, x = ~method, y = ~count, type = "bar",
            marker = list(color = c("#E74C3C", "#F39C12", "#9B59B6"))) |>
      trade_plotly_theme(
        title = "Anomalies by Detection Method",
        xaxis_title = "Method",
        yaxis_title = "Count"
      )
  })

  output$anomaly_hs_bar <- renderPlotly({
    req(filtered_data())
    hs_anomalies <- filtered_data() |>
      filter(is_anomaly) |>
      group_by(hs_chapter) |>
      summarise(count = n(), .groups = "drop") |>
      arrange(desc(count)) |>
      head(15)

    plot_ly(hs_anomalies, x = ~reorder(hs_chapter, count), y = ~count,
            type = "bar", marker = list(color = "#E67E22")) |>
      trade_plotly_theme(
        title = "Anomalies by HS Chapter",
        xaxis_title = "HS Chapter",
        yaxis_title = "Count"
      )
  })
}

# Run the application
shinyApp(ui = ui, server = server)
