# Customs Anomaly Visualization

![R 4.3+](https://img.shields.io/badge/R-4.3%2B-blue.svg)
![Shiny](https://img.shields.io/badge/Shiny-1.8%2B-brightgreen.svg)
![License](https://img.shields.io/badge/License-Apache%202.0-orange.svg)

## Overview

Interactive R Shiny dashboard for visualizing trade anomalies in customs data. The application provides multi-dimensional scatter plots, time series anomaly highlighting, geographic risk heatmaps, and drill-down entity analysis to support customs fraud detection and trade risk analytics.

## Screenshots

| Dashboard View | Description |
|---|---|
| ![Trade Volume Overview](docs/screenshots/trade_volume.png) | Time series visualization with anomaly highlights showing trade volume trends and flagged transactions over configurable date ranges. |
| ![Risk Scatter Plot](docs/screenshots/risk_scatter.png) | Multi-dimensional scatter plot of declared value vs. weight, colored by risk score, enabling visual identification of outlier shipments. |
| ![Geographic Heatmap](docs/screenshots/geo_heatmap.png) | Interactive Leaflet map displaying trade volume and risk concentration by country of origin and destination. |
| ![Entity Analysis](docs/screenshots/entity_analysis.png) | Drill-down data table for importers and exporters with sortable columns, search, and linked anomaly details. |

## Features

- **Trade Volume Overview** -- Time series with anomaly highlighting using Plotly interactive charts
- **Risk Scatter Plot** -- Declared value vs. weight scatter plot colored by risk score with configurable thresholds
- **Geographic Heatmap** -- Leaflet-based choropleth map showing trade volume and risk by country
- **Entity Analysis** -- Searchable, sortable data tables with drill-down for importers and exporters
- **Anomaly Details** -- Detailed view of flagged transactions with full declaration metadata
- **Statistical Anomaly Detection** -- IQR, z-score, Isolation Forest, and DBSCAN-based detection methods
- **Flexible Filtering** -- Date range, country, HS code, and anomaly threshold filters across all views
- **Database Support** -- CSV and database adapters for loading trade data

## Installation

### Prerequisites

- R >= 4.3.0
- RStudio (recommended) or R command line

### Install Dependencies

```r
install.packages(c(
  "shiny", "plotly", "leaflet", "DT", "dplyr", "ggplot2",
  "dbscan", "isotree", "tidyr", "readr", "lubridate",
  "shinydashboard", "DBI", "countrycode", "testthat"
))
```

### Run Locally

```bash
# Clone the repository
git clone https://github.com/your-org/customs-anomaly-viz.git
cd customs-anomaly-viz

# Run the app
make run
# or
Rscript -e "shiny::runApp('app.R', port = 3838)"
```

## Deployment

### Docker

```bash
# Build and run with Docker Compose
docker-compose up --build

# Or build standalone
docker build -t customs-anomaly-viz .
docker run -p 3838:3838 customs-anomaly-viz
```

### Shiny Server

Deploy to [Shiny Server](https://posit.co/products/open-source/shinyserver/) or [Posit Connect](https://posit.co/products/enterprise/connect/) by copying the project directory to the server's application directory.

## Testing

```bash
make test
# or
Rscript -e "testthat::test_dir('tests/testthat')"
```

## Project Structure

```
customs-anomaly-viz/
├── app.R                    # Main Shiny application
├── R/
│   ├── data_loader.R        # Data loading and preprocessing
│   ├── anomaly_engine.R     # Statistical anomaly detection
│   ├── plot_helpers.R       # Custom ggplot2/plotly themes and builders
│   ├── geo_utils.R          # Geographic data processing
│   └── filters.R            # Reactive filter logic
├── tests/
│   ├── testthat.R
│   └── testthat/
│       ├── test-anomaly_engine.R
│       ├── test-data_loader.R
│       └── test-geo_utils.R
├── data/
│   └── sample_trades.csv    # Synthetic sample data (500 rows)
├── DESCRIPTION
├── NAMESPACE
├── LICENSE
├── Dockerfile
├── docker-compose.yml
├── Makefile
└── .gitignore
```

## License

This project is licensed under the Apache License 2.0. See the [LICENSE](LICENSE) file for details.
