#' Geographic Data Processing Utilities
#'
#' Functions for country code mapping, coordinate lookup, and
#' geographic data enrichment for trade visualizations.

#' Convert country names or ISO2 codes to ISO3 codes
#'
#' Uses the countrycode package for robust country code conversion.
#'
#' @param countries Character vector of country names or ISO2 codes.
#' @param from Character. Source format: "country.name", "iso2c", or "iso3c".
#'   Defaults to "iso2c".
#' @return Character vector of ISO3 country codes.
#' @export
country_to_iso3 <- function(countries, from = "iso2c") {
  if (!is.character(countries)) {
    stop("Input must be a character vector.", call. = FALSE)
  }

  valid_origins <- c("country.name", "iso2c", "iso3c")
  if (!from %in% valid_origins) {
    stop("Parameter 'from' must be one of: ",
         paste(valid_origins, collapse = ", "), call. = FALSE)
  }

  if (from == "iso3c") {
    return(countries)
  }

  suppressWarnings(
    countrycode::countrycode(countries, origin = from, destination = "iso3c")
  )
}

#' Get coordinates (latitude, longitude) for countries
#'
#' Returns approximate centroid coordinates for countries based on
#' a built-in lookup table.
#'
#' @param countries Character vector of ISO2 country codes.
#' @return A data frame with columns: country, lat, lon.
#' @export
country_to_coords <- function(countries) {
  if (!is.character(countries)) {
    stop("Input must be a character vector.", call. = FALSE)
  }

  coords_lookup <- get_coords_lookup()

  result <- data.frame(
    country = countries,
    lat = NA_real_,
    lon = NA_real_,
    stringsAsFactors = FALSE
  )

  matched <- match(toupper(countries), coords_lookup$code)
  result$lat <- coords_lookup$lat[matched]
  result$lon <- coords_lookup$lon[matched]

  result
}

#' Get a data frame of country coordinates for trade data
#'
#' Aggregates trade data by origin country and joins geographic coordinates
#' for mapping purposes.
#'
#' @param trade_data A tibble with columns: origin_country, declared_value, risk_score.
#' @return A tibble with columns: origin_country, total_value, avg_risk,
#'   n_transactions, lat, lon.
#' @export
get_country_coords_df <- function(trade_data) {
  country_summary <- trade_data |>
    dplyr::group_by(origin_country = .data$origin_country) |>
    dplyr::summarise(
      total_value = sum(.data$declared_value, na.rm = TRUE),
      avg_risk = mean(.data$risk_score, na.rm = TRUE),
      n_transactions = dplyr::n(),
      .groups = "drop"
    )

  coords <- country_to_coords(country_summary$origin_country)

  country_summary$lat <- coords$lat
  country_summary$lon <- coords$lon

  # Remove countries without coordinates
  country_summary <- country_summary |>
    dplyr::filter(!is.na(.data$lat), !is.na(.data$lon))

  country_summary
}

#' Built-in country coordinates lookup table
#'
#' Returns a data frame of ISO2 country codes with approximate centroid
#' latitude and longitude values for the most common trading nations.
#'
#' @return A data frame with columns: code, lat, lon.
#' @keywords internal
get_coords_lookup <- function() {
  data.frame(
    code = c(
      "AF", "AL", "DZ", "AR", "AU", "AT", "AZ", "BD", "BY", "BE",
      "BR", "BG", "CA", "CL", "CN", "CO", "HR", "CZ", "DK", "EG",
      "EE", "ET", "FI", "FR", "DE", "GH", "GR", "HK", "HU", "IN",
      "ID", "IR", "IQ", "IE", "IL", "IT", "JP", "JO", "KZ", "KE",
      "KR", "KW", "LV", "LB", "LT", "MY", "MX", "MA", "NL", "NZ",
      "NG", "NO", "PK", "PA", "PE", "PH", "PL", "PT", "QA", "RO",
      "RU", "SA", "SG", "SK", "SI", "ZA", "ES", "SE", "CH", "TW",
      "TH", "TR", "UA", "AE", "GB", "US", "UY", "UZ", "VN", "YE"
    ),
    lat = c(
      33.0, 41.2, 28.0, -34.6, -25.3, 47.5, 40.4, 23.7, 53.7, 50.8,
      -14.2, 42.7, 56.1, -35.7, 35.9, 4.6, 45.1, 49.8, 56.3, 26.8,
      58.6, 9.1, 61.9, 46.2, 51.2, 7.9, 39.1, 22.3, 47.2, 20.6,
      -0.8, 32.4, 33.2, 53.1, 31.0, 41.9, 36.2, 30.6, 48.0, -0.02,
      35.9, 29.3, 56.9, 33.9, 55.2, 4.2, 23.6, 32.0, 52.1, -40.9,
      9.1, 60.5, 30.4, 8.5, -9.2, 12.9, 51.9, 39.4, 25.4, 45.9,
      61.5, 23.9, 1.4, 48.7, 46.2, -30.6, 40.5, 60.1, 46.8, 23.7,
      15.9, 38.9, 48.4, 23.4, 55.4, 37.1, -32.5, 41.4, 14.1, 15.6
    ),
    lon = c(
      65.0, 20.2, 1.7, -58.4, 133.8, 14.6, 49.9, 90.4, 27.9, 4.5,
      -51.9, 25.5, -106.3, -71.5, 104.2, -74.3, 15.2, 15.5, 9.5, 30.8,
      25.0, 40.5, 25.7, 2.2, 10.5, -1.0, 21.8, 114.2, 19.5, 79.0,
      113.9, 53.7, 43.7, -7.7, 34.9, 12.6, 138.3, 36.2, 68.0, 37.9,
      127.8, 47.5, 24.1, 35.5, 23.9, 101.7, -102.6, -5.0, 5.3, 174.9,
      8.7, 8.5, 69.3, -80.8, -75.0, 122.0, 19.1, -8.2, 51.2, 25.0,
      105.3, 45.1, 103.8, 19.7, 15.0, 22.9, -3.7, 18.6, 8.2, 121.0,
      100.9, 35.2, 31.2, 53.8, -3.4, -95.7, -55.8, 64.6, 108.3, 48.5
    ),
    stringsAsFactors = FALSE
  )
}

#' Validate country codes
#'
#' Checks which country codes in a vector are valid ISO2 codes.
#'
#' @param codes Character vector of country codes to validate.
#' @return A logical vector. TRUE if the code is a valid ISO2 country code.
#' @keywords internal
validate_country_codes <- function(codes) {
  lookup <- get_coords_lookup()
  toupper(codes) %in% lookup$code
}
