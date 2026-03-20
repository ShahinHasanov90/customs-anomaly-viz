#' Reactive Filter Logic for Shiny App
#'
#' Provides filter functions and reactive helpers for applying user-selected
#' filters across all dashboard views.

#' Apply filters to trade data
#'
#' Filters a trade data tibble based on date range, country, HS code,
#' and anomaly threshold criteria.
#'
#' @param trade_data A tibble of trade data.
#' @param date_range A length-2 Date vector with start and end dates.
#'   NULL to skip date filtering.
#' @param countries Character vector of origin country codes to include.
#'   NULL or empty to include all.
#' @param hs_codes Character vector of HS codes (or prefixes) to include.
#'   NULL or empty to include all.
#' @param risk_threshold Numeric. Minimum risk score to include.
#'   NULL to skip risk filtering.
#' @return A filtered tibble.
#' @export
apply_filters <- function(trade_data,
                          date_range = NULL,
                          countries = NULL,
                          hs_codes = NULL,
                          risk_threshold = NULL) {

  filtered <- trade_data

  # Date range filter
  if (!is.null(date_range) && length(date_range) == 2) {
    filtered <- filtered |>
      dplyr::filter(
        .data$date >= date_range[1],
        .data$date <= date_range[2]
      )
  }

  # Country filter
  if (!is.null(countries) && length(countries) > 0) {
    filtered <- filtered |>
      dplyr::filter(.data$origin_country %in% countries)
  }

  # HS code filter (prefix match)
  if (!is.null(hs_codes) && length(hs_codes) > 0) {
    hs_pattern <- paste0("^(", paste(hs_codes, collapse = "|"), ")")
    filtered <- filtered |>
      dplyr::filter(grepl(hs_pattern, .data$hs_code))
  }

  # Risk threshold filter
  if (!is.null(risk_threshold) && is.numeric(risk_threshold)) {
    if ("risk_score" %in% names(filtered)) {
      filtered <- filtered |>
        dplyr::filter(.data$risk_score >= risk_threshold)
    }
  }

  filtered
}

#' Create Shiny filter input module UI
#'
#' Generates the sidebar filter inputs for the dashboard.
#'
#' @param id Character. Module namespace ID.
#' @param trade_data A tibble of trade data used to populate filter choices.
#' @return A Shiny tag list of filter input elements.
#' @keywords internal
filter_sidebar_ui <- function(id, trade_data) {
  ns <- shiny::NS(id)

  countries <- sort(unique(trade_data$origin_country))
  hs_chapters <- sort(unique(substr(trade_data$hs_code, 1, 2)))
  date_min <- min(trade_data$date, na.rm = TRUE)
  date_max <- max(trade_data$date, na.rm = TRUE)

  shiny::tagList(
    shiny::dateRangeInput(
      ns("date_range"),
      label = "Date Range:",
      start = date_min,
      end = date_max,
      min = date_min,
      max = date_max
    ),
    shiny::selectInput(
      ns("countries"),
      label = "Origin Country:",
      choices = c("All" = "", countries),
      selected = "",
      multiple = TRUE
    ),
    shiny::selectInput(
      ns("hs_codes"),
      label = "HS Chapter:",
      choices = c("All" = "", hs_chapters),
      selected = "",
      multiple = TRUE
    ),
    shiny::sliderInput(
      ns("risk_threshold"),
      label = "Minimum Risk Score:",
      min = 0,
      max = 1,
      value = 0,
      step = 0.05
    )
  )
}

#' Create Shiny filter module server
#'
#' Reactive server logic that returns filtered trade data based on
#' user input selections.
#'
#' @param id Character. Module namespace ID.
#' @param trade_data A reactive expression returning a tibble of trade data.
#' @return A reactive expression returning the filtered trade data.
#' @keywords internal
filter_server <- function(id, trade_data) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::reactive({
      req(trade_data())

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

      risk_threshold <- if (is.null(input$risk_threshold) || input$risk_threshold == 0) {
        NULL
      } else {
        input$risk_threshold
      }

      apply_filters(
        trade_data(),
        date_range = input$date_range,
        countries = countries,
        hs_codes = hs_codes,
        risk_threshold = risk_threshold
      )
    })
  })
}
