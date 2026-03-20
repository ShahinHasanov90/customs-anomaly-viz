library(testthat)
library(dplyr)

# Source the data loader
source(file.path("..", "..", "R", "data_loader.R"))

# --- CSV Loading Tests ---

test_that("load_trade_csv loads sample data correctly", {
  csv_path <- file.path("..", "..", "data", "sample_trades.csv")
  skip_if_not(file.exists(csv_path), "Sample data file not found")

  data <- load_trade_csv(csv_path)
  expect_s3_class(data, "tbl_df")
  expect_true(nrow(data) >= 100)
  expect_true("declaration_id" %in% names(data))
  expect_true("declared_value" %in% names(data))
})

test_that("load_trade_csv errors on missing file", {
  expect_error(load_trade_csv("nonexistent_file.csv"), "File not found")
})

test_that("load_trade_csv returns expected columns", {
  csv_path <- file.path("..", "..", "data", "sample_trades.csv")
  skip_if_not(file.exists(csv_path), "Sample data file not found")

  data <- load_trade_csv(csv_path)
  expected_cols <- c("declaration_id", "date", "hs_code", "origin_country",
                     "dest_country", "declared_value", "weight_kg",
                     "importer", "exporter", "risk_score")
  expect_true(all(expected_cols %in% names(data)))
})

# --- Preprocessing Tests ---

test_that("preprocess_trades adds derived columns", {
  csv_path <- file.path("..", "..", "data", "sample_trades.csv")
  skip_if_not(file.exists(csv_path), "Sample data file not found")

  raw <- load_trade_csv(csv_path)
  processed <- preprocess_trades(raw)

  expect_true("value_per_kg" %in% names(processed))
  expect_true("hs_chapter" %in% names(processed))
  expect_true("trade_year" %in% names(processed))
  expect_true("trade_month" %in% names(processed))
})

test_that("preprocess_trades errors on missing columns", {
  bad_data <- tibble(x = 1:10, y = 1:10)
  expect_error(preprocess_trades(bad_data), "Missing required columns")
})

test_that("validate_trade_schema rejects bad date type", {
  bad_data <- tibble(
    declaration_id = "A1",
    date = "2024-01-01",
    hs_code = "01",
    origin_country = "US",
    dest_country = "CN",
    declared_value = 100,
    weight_kg = 50
  )
  expect_error(validate_trade_schema(bad_data), "Date")
})
