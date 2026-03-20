library(testthat)

# Source the anomaly engine
source(file.path("..", "..", "R", "anomaly_engine.R"))

# --- IQR Method Tests ---

test_that("detect_anomalies_iqr flags extreme outliers", {
  x <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 100)
  result <- detect_anomalies_iqr(x)
  expect_true(result[10])
  expect_false(result[5])
})

test_that("detect_anomalies_iqr returns logical vector of correct length", {
  x <- rnorm(50)
  result <- detect_anomalies_iqr(x)
  expect_type(result, "logical")
  expect_length(result, 50)
})

test_that("detect_anomalies_iqr rejects non-numeric input", {
  expect_error(detect_anomalies_iqr(c("a", "b", "c")), "numeric")
})

test_that("detect_anomalies_iqr handles small samples gracefully", {
  x <- c(1, 2)
  result <- detect_anomalies_iqr(x)
  expect_equal(result, c(FALSE, FALSE))
})

test_that("detect_anomalies_iqr respects custom factor", {
  x <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 20)
  strict <- detect_anomalies_iqr(x, factor = 1.0)
  lenient <- detect_anomalies_iqr(x, factor = 3.0)
  # Stricter factor should flag at least as many as lenient

expect_gte(sum(strict), sum(lenient))
})

# --- Z-Score Method Tests ---

test_that("detect_anomalies_zscore flags statistical outliers", {
  set.seed(42)
  x <- c(rnorm(99, mean = 10, sd = 1), 50)
  result <- detect_anomalies_zscore(x, threshold = 3.0)
  expect_true(result[100])
})

test_that("detect_anomalies_zscore returns all FALSE for constant input", {
  x <- rep(5, 20)
  result <- detect_anomalies_zscore(x)
  expect_true(all(!result))
})

test_that("detect_anomalies_zscore rejects non-numeric input", {
  expect_error(detect_anomalies_zscore(c("x", "y")), "numeric")
})

# --- DBSCAN Method Tests ---

test_that("detect_anomalies_dbscan identifies noise points", {
  set.seed(123)
  cluster1 <- data.frame(x = rnorm(30, 0, 0.3), y = rnorm(30, 0, 0.3))
  outlier <- data.frame(x = 10, y = 10)
  data <- rbind(cluster1, outlier)
  result <- detect_anomalies_dbscan(data, eps = 0.5, min_pts = 5)
  # The far-away outlier should be flagged
expect_true(result[31])
})

test_that("detect_anomalies_dbscan returns logical vector", {
  set.seed(42)
  data <- data.frame(x = rnorm(20), y = rnorm(20))
  result <- detect_anomalies_dbscan(data)
  expect_type(result, "logical")
  expect_length(result, 20)
})

test_that("detect_anomalies_dbscan rejects non-data-frame input", {
  expect_error(detect_anomalies_dbscan("not_a_df"), "data frame or matrix")
})

test_that("detect_anomalies_dbscan handles scaling", {
  set.seed(42)
  data <- data.frame(x = rnorm(30, 1000, 100), y = rnorm(30, 0.01, 0.001))
  result_scaled <- detect_anomalies_dbscan(data, scale = TRUE)
  result_unscaled <- detect_anomalies_dbscan(data, scale = FALSE)
  expect_type(result_scaled, "logical")
  expect_type(result_unscaled, "logical")
})
