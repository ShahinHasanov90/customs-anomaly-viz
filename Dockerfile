FROM rocker/shiny:4.3.2

LABEL maintainer="Shahin Hasanov"
LABEL description="Customs Anomaly Visualization Dashboard"

# Install system dependencies
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libudunits2-dev \
    && rm -rf /var/lib/apt/lists/*

# Install R packages
RUN R -e "install.packages(c( \
  'shiny', \
  'shinydashboard', \
  'plotly', \
  'leaflet', \
  'DT', \
  'dplyr', \
  'tidyr', \
  'ggplot2', \
  'readr', \
  'lubridate', \
  'dbscan', \
  'DBI', \
  'countrycode', \
  'isotree' \
), repos = 'https://cran.r-project.org')"

# Copy application files
COPY app.R /srv/shiny-server/app.R
COPY R/ /srv/shiny-server/R/
COPY data/ /srv/shiny-server/data/

# Set permissions
RUN chown -R shiny:shiny /srv/shiny-server

# Expose Shiny port
EXPOSE 3838

# Run as shiny user
USER shiny

# Start Shiny app
CMD ["R", "-e", "shiny::runApp('/srv/shiny-server/app.R', host = '0.0.0.0', port = 3838)"]
