.PHONY: run test build clean docker-build docker-run lint

# Run the Shiny app locally
run:
	Rscript -e "shiny::runApp('app.R', port = 3838, launch.browser = TRUE)"

# Run tests
test:
	Rscript -e "testthat::test_dir('tests/testthat')"

# Build the R package
build:
	R CMD build .

# Check the R package
check:
	R CMD check --as-cran *.tar.gz

# Install dependencies
deps:
	Rscript -e "install.packages(c('shiny', 'shinydashboard', 'plotly', 'leaflet', 'DT', 'dplyr', 'tidyr', 'ggplot2', 'readr', 'lubridate', 'dbscan', 'DBI', 'countrycode', 'testthat', 'isotree'), repos = 'https://cran.r-project.org')"

# Lint R code
lint:
	Rscript -e "if (requireNamespace('lintr', quietly = TRUE)) lintr::lint_dir('R')"

# Docker build
docker-build:
	docker build -t customs-anomaly-viz .

# Docker run
docker-run:
	docker run -p 3838:3838 customs-anomaly-viz

# Docker compose up
docker-up:
	docker-compose up --build -d

# Docker compose down
docker-down:
	docker-compose down

# Clean build artifacts
clean:
	rm -rf *.tar.gz *.Rcheck
	rm -rf man/*.Rd
