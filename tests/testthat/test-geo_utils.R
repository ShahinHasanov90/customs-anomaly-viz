library(testthat)

# Source geo utilities
source(file.path("..", "..", "R", "geo_utils.R"))

test_that("country_to_coords returns correct structure", {
  result <- country_to_coords(c("US", "CN", "DE"))
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 3)
  expect_true(all(c("country", "lat", "lon") %in% names(result)))
})

test_that("country_to_coords returns valid coordinates for known countries", {
  result <- country_to_coords("US")
  expect_true(!is.na(result$lat))
  expect_true(!is.na(result$lon))
  expect_true(result$lat > 20 && result$lat < 50)
  expect_true(result$lon < -50 && result$lon > -130)
})

test_that("country_to_coords returns NA for unknown country", {
  result <- country_to_coords("ZZ")
  expect_true(is.na(result$lat))
  expect_true(is.na(result$lon))
})

test_that("country_to_coords rejects non-character input", {
  expect_error(country_to_coords(123), "character")
})

test_that("validate_country_codes correctly identifies valid and invalid codes", {
  valid <- validate_country_codes(c("US", "CN", "DE"))
  expect_true(all(valid))

  invalid <- validate_country_codes(c("ZZ", "XX", "QQ"))
  expect_true(all(!invalid))
})

test_that("get_coords_lookup returns a data frame with correct structure", {
  lookup <- get_coords_lookup()
  expect_true(is.data.frame(lookup))
  expect_true(all(c("code", "lat", "lon") %in% names(lookup)))
  expect_true(nrow(lookup) > 50)
})

test_that("country_to_iso3 rejects invalid from parameter", {
  expect_error(country_to_iso3("US", from = "invalid"), "must be one of")
})
