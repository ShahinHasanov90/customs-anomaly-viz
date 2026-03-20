#' Data Loading and Preprocessing for Customs Trade Data
#'
#' Functions to load trade data from CSV files and database connections,
#' and preprocess them for anomaly detection and visualization.

#' Load trade data from a CSV file
#'
#' Reads a CSV file containing customs trade declarations and parses
#' columns to appropriate types.
#'
#' @param file_path Character string. Path to the CSV file.
#' @param col_types Optional readr column specification. If NULL, uses defaults.
#' @return A tibble with parsed trade data.
#' @export
load_trade_csv <- function(file_path, col_types = NULL) {
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path, call. = FALSE)
  }

  if (is.null(col_types)) {
    col_types <- readr::cols(
      declaration_id = readr::col_character(),
      date = readr::col_date(format = "%Y-%m-%d"),
      hs_code = readr::col_character(),
      origin_country = readr::col_character(),
      dest_country = readr::col_character(),
      declared_value = readr::col_double(),
      weight_kg = readr::col_double(),
      importer = readr::col_character(),
      exporter = readr::col_character(),
      risk_score = readr::col_double()
    )
  }

  trade_data <- readr::read_csv(file_path, col_types = col_types, show_col_types = FALSE)
  trade_data
}

#' Load trade data from a database connection
#'
#' Queries a database table for customs trade declarations. Supports any
#' DBI-compatible database backend.
#'
#' @param con A DBI database connection object.
#' @param table_name Character string. Name of the table to query. Defaults to "trades".
#' @param limit Integer or NULL. Maximum number of rows to return. NULL for no limit.
#' @return A tibble with trade data.
#' @export
load_trade_db <- function(con, table_name = "trades", limit = NULL) {
  if (!DBI::dbIsValid(con)) {
    stop("Invalid database connection.", call. = FALSE)
  }

  if (!table_name %in% DBI::dbListTables(con)) {
    stop("Table '", table_name, "' not found in database.", call. = FALSE)
  }

  query <- paste0("SELECT * FROM ", table_name)
  if (!is.null(limit)) {
    query <- paste0(query, " LIMIT ", as.integer(limit))
  }


  trade_data <- DBI::dbGetQuery(con, query)
  trade_data <- dplyr::as_tibble(trade_data)

  # Parse date column if it exists as character

  if ("date" %in% names(trade_data) && is.character(trade_data$date)) {
    trade_data$date <- lubridate::ymd(trade_data$date)
  }

  trade_data
}

#' Preprocess trade data for analysis
#'
#' Cleans and enriches trade data by adding derived columns such as
#' value-per-kg ratio, HS chapter classification, and date components.
#'
#' @param trade_data A tibble of trade data with standard column names.
#' @return A tibble with additional derived columns.
#' @export
preprocess_trades <- function(trade_data) {
  required_cols <- c("declaration_id", "date", "hs_code", "origin_country",
                     "dest_country", "declared_value", "weight_kg")

  missing_cols <- setdiff(required_cols, names(trade_data))
  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  trade_data <- trade_data |>
    dplyr::mutate(
      value_per_kg = dplyr::if_else(
        .data$weight_kg > 0,
        .data$declared_value / .data$weight_kg,
        NA_real_
      ),
      hs_chapter = substr(.data$hs_code, 1, 2),
      trade_year = lubridate::year(.data$date),
      trade_month = lubridate::month(.data$date),
      trade_week = lubridate::isoweek(.data$date)
    )

  # Remove rows with NA in critical numeric fields
  trade_data <- trade_data |>
    dplyr::filter(
      !is.na(.data$declared_value),
      !is.na(.data$weight_kg)
    )

  trade_data
}

#' Validate trade data schema
#'
#' Checks that a trade data tibble has the expected columns and types.
#'
#' @param trade_data A tibble to validate.
#' @return TRUE if valid, otherwise throws an error.
#' @keywords internal
validate_trade_schema <- function(trade_data) {
  expected_cols <- c("declaration_id", "date", "hs_code", "origin_country",
                     "dest_country", "declared_value", "weight_kg")

  missing <- setdiff(expected_cols, names(trade_data))
  if (length(missing) > 0) {
    stop("Schema validation failed. Missing columns: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }

  if (!inherits(trade_data$date, "Date")) {
    stop("Column 'date' must be of type Date.", call. = FALSE)
  }

  if (!is.numeric(trade_data$declared_value)) {
    stop("Column 'declared_value' must be numeric.", call. = FALSE)
  }

  if (!is.numeric(trade_data$weight_kg)) {
    stop("Column 'weight_kg' must be numeric.", call. = FALSE)
  }

  TRUE
}
