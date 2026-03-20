#' Custom Plot Themes and Chart Builders for Trade Data
#'
#' Provides consistent ggplot2 and plotly themes and helper functions
#' for building trade data visualizations.

#' Custom ggplot2 theme for trade visualizations
#'
#' A clean, professional theme based on theme_minimal with custom
#' typography and color settings.
#'
#' @param base_size Numeric. Base font size. Defaults to 12.
#' @return A ggplot2 theme object.
#' @export
trade_ggplot_theme <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", size = base_size * 1.3, margin = ggplot2::margin(b = 10)
      ),
      plot.subtitle = ggplot2::element_text(
        color = "#555555", size = base_size * 0.9, margin = ggplot2::margin(b = 15)
      ),
      axis.title = ggplot2::element_text(face = "bold", size = base_size * 0.9),
      axis.text = ggplot2::element_text(size = base_size * 0.8),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold", size = base_size * 0.85),
      legend.text = ggplot2::element_text(size = base_size * 0.8),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#E0E0E0", linewidth = 0.3),
      strip.text = ggplot2::element_text(face = "bold", size = base_size * 0.9),
      plot.margin = ggplot2::margin(15, 15, 15, 15)
    )
}

#' Apply custom plotly layout for trade visualizations
#'
#' Applies a consistent plotly layout with custom fonts, colors, and margins.
#'
#' @param p A plotly object.
#' @param title Character. Plot title. Defaults to "".
#' @param xaxis_title Character. X-axis title. Defaults to "".
#' @param yaxis_title Character. Y-axis title. Defaults to "".
#' @return A modified plotly object.
#' @export
trade_plotly_theme <- function(p, title = "", xaxis_title = "", yaxis_title = "") {
  plotly::layout(
    p,
    title = list(
      text = title,
      font = list(size = 16, color = "#333333", family = "Arial")
    ),
    xaxis = list(
      title = list(text = xaxis_title, font = list(size = 12)),
      gridcolor = "#E0E0E0",
      zerolinecolor = "#E0E0E0"
    ),
    yaxis = list(
      title = list(text = yaxis_title, font = list(size = 12)),
      gridcolor = "#E0E0E0",
      zerolinecolor = "#E0E0E0"
    ),
    paper_bgcolor = "#FFFFFF",
    plot_bgcolor = "#FAFAFA",
    margin = list(l = 60, r = 30, t = 60, b = 60),
    legend = list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = -0.15
    ),
    hoverlabel = list(
      bgcolor = "#333333",
      font = list(color = "#FFFFFF", size = 11)
    )
  )
}

#' Risk score color palette
#'
#' Returns a color for a risk score on a green-yellow-red gradient.
#'
#' @param scores Numeric vector of risk scores (0 to 1).
#' @return Character vector of hex color codes.
#' @keywords internal
risk_color_palette <- function(scores) {
  color_func <- grDevices::colorRampPalette(c("#2ECC71", "#F1C40F", "#E74C3C"))
  bins <- cut(scores, breaks = seq(0, 1, length.out = 101), include.lowest = TRUE, labels = FALSE)
  colors <- color_func(100)
  colors[bins]
}

#' Build a time series plot with anomaly highlights
#'
#' Creates a plotly time series chart showing trade volume over time,
#' with anomalous points highlighted in red.
#'
#' @param trade_data A tibble with columns: date, declared_value, and optionally is_anomaly.
#' @param date_col Character. Name of the date column. Defaults to "date".
#' @param value_col Character. Name of the value column. Defaults to "declared_value".
#' @param anomaly_col Character or NULL. Name of the anomaly flag column. Defaults to "is_anomaly".
#' @return A plotly object.
#' @export
build_timeseries <- function(trade_data,
                             date_col = "date",
                             value_col = "declared_value",
                             anomaly_col = "is_anomaly") {

  # Aggregate daily totals
  daily_data <- trade_data |>
    dplyr::group_by(date = .data[[date_col]]) |>
    dplyr::summarise(
      total_value = sum(.data[[value_col]], na.rm = TRUE),
      n_transactions = dplyr::n(),
      n_anomalies = if (!is.null(anomaly_col) && anomaly_col %in% names(trade_data)) {
        sum(.data[[anomaly_col]], na.rm = TRUE)
      } else {
        0L
      },
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$date)

  p <- plotly::plot_ly(daily_data, x = ~date, y = ~total_value, type = "scatter",
                       mode = "lines+markers",
                       line = list(color = "#3498DB", width = 2),
                       marker = list(size = 5, color = "#3498DB"),
                       name = "Trade Volume",
                       hovertemplate = paste(
                         "<b>Date:</b> %{x}<br>",
                         "<b>Total Value:</b> $%{y:,.0f}<br>",
                         "<extra></extra>"
                       ))

  # Highlight days with anomalies
  anomaly_days <- daily_data |> dplyr::filter(.data$n_anomalies > 0)
  if (nrow(anomaly_days) > 0) {
    p <- p |>
      plotly::add_markers(
        data = anomaly_days,
        x = ~date, y = ~total_value,
        marker = list(size = 10, color = "#E74C3C", symbol = "diamond"),
        name = "Anomaly Detected",
        hovertemplate = paste(
          "<b>Date:</b> %{x}<br>",
          "<b>Total Value:</b> $%{y:,.0f}<br>",
          "<b>Anomalies:</b> ", anomaly_days$n_anomalies, "<br>",
          "<extra></extra>"
        )
      )
  }

  p |> trade_plotly_theme(
    title = "Trade Volume Over Time",
    xaxis_title = "Date",
    yaxis_title = "Total Declared Value (USD)"
  )
}

#' Build a risk scatter plot
#'
#' Creates a plotly scatter plot of declared value vs. weight,
#' colored by risk score.
#'
#' @param trade_data A tibble with columns: declared_value, weight_kg, risk_score.
#' @return A plotly object.
#' @export
build_risk_scatter <- function(trade_data) {
  p <- plotly::plot_ly(
    trade_data,
    x = ~weight_kg,
    y = ~declared_value,
    color = ~risk_score,
    colors = c("#2ECC71", "#F1C40F", "#E74C3C"),
    type = "scatter",
    mode = "markers",
    marker = list(size = 8, opacity = 0.7),
    text = ~paste(
      "ID:", declaration_id,
      "<br>HS Code:", hs_code,
      "<br>Origin:", origin_country,
      "<br>Value: $", format(declared_value, big.mark = ","),
      "<br>Weight:", format(weight_kg, big.mark = ","), "kg",
      "<br>Risk Score:", round(risk_score, 3)
    ),
    hoverinfo = "text"
  )

  p |> trade_plotly_theme(
    title = "Declared Value vs. Weight (colored by Risk Score)",
    xaxis_title = "Weight (kg)",
    yaxis_title = "Declared Value (USD)"
  )
}

#' Build a geographic scatter on a leaflet map
#'
#' Creates a leaflet map with circle markers sized by trade volume
#' and colored by average risk score for each origin country.
#'
#' @param trade_summary A tibble with columns: origin_country, lat, lon,
#'   total_value, avg_risk.
#' @return A leaflet map object.
#' @export
build_geo_scatter <- function(trade_summary) {
  colors <- risk_color_palette(trade_summary$avg_risk)

  leaflet::leaflet(trade_summary) |>
    leaflet::addTiles() |>
    leaflet::addCircleMarkers(
      lat = ~lat,
      lng = ~lon,
      radius = ~scales::rescale(log1p(total_value), to = c(5, 25)),
      color = colors,
      fillColor = colors,
      fillOpacity = 0.7,
      stroke = TRUE,
      weight = 1,
      popup = ~paste(
        "<strong>", origin_country, "</strong><br>",
        "Total Value: $", format(total_value, big.mark = ","), "<br>",
        "Avg Risk Score: ", round(avg_risk, 3), "<br>",
        "Transactions: ", n_transactions
      )
    )
}
