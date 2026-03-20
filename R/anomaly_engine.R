#' Statistical Anomaly Detection for Trade Data
#'
#' Provides multiple anomaly detection methods including IQR-based,
#' z-score, Isolation Forest, and DBSCAN clustering approaches.

#' Detect anomalies using the IQR method
#'
#' Flags values that fall outside the interquartile range multiplied
#' by a configurable factor.
#'
#' @param x Numeric vector of values to check for anomalies.
#' @param factor Numeric. Multiplier for the IQR to define outlier bounds.
#'   Defaults to 1.5 (standard Tukey fence).
#' @return A logical vector. TRUE indicates an anomaly.
#' @export
detect_anomalies_iqr <- function(x, factor = 1.5) {
  if (!is.numeric(x)) {
    stop("Input must be a numeric vector.", call. = FALSE)
  }

  if (length(x) < 4) {
    warning("Fewer than 4 observations; IQR method may be unreliable.")
    return(rep(FALSE, length(x)))
  }

  q1 <- stats::quantile(x, 0.25, na.rm = TRUE)
  q3 <- stats::quantile(x, 0.75, na.rm = TRUE)
  iqr_val <- q3 - q1

  lower_bound <- q1 - factor * iqr_val
  upper_bound <- q3 + factor * iqr_val

  is_anomaly <- !is.na(x) & (x < lower_bound | x > upper_bound)
  is_anomaly
}

#' Detect anomalies using the z-score method
#'
#' Flags values whose z-score exceeds a configurable threshold.
#'
#' @param x Numeric vector of values to check for anomalies.
#' @param threshold Numeric. Z-score threshold for flagging anomalies.
#'   Defaults to 3.0.
#' @return A logical vector. TRUE indicates an anomaly.
#' @export
detect_anomalies_zscore <- function(x, threshold = 3.0) {
  if (!is.numeric(x)) {
    stop("Input must be a numeric vector.", call. = FALSE)
  }

  if (length(x) < 3) {
    warning("Fewer than 3 observations; z-score method may be unreliable.")
    return(rep(FALSE, length(x)))
  }

  x_mean <- mean(x, na.rm = TRUE)
  x_sd <- stats::sd(x, na.rm = TRUE)

  if (x_sd == 0) {
    return(rep(FALSE, length(x)))
  }

  z_scores <- abs((x - x_mean) / x_sd)
  is_anomaly <- !is.na(z_scores) & z_scores > threshold
  is_anomaly
}

#' Detect anomalies using Isolation Forest
#'
#' Wraps the isotree package to perform Isolation Forest anomaly detection
#' on multivariate trade data.
#'
#' @param data A data frame or matrix of numeric features.
#' @param threshold Numeric. Anomaly score threshold (0 to 1). Values above
#'   this threshold are flagged as anomalies. Defaults to 0.7.
#' @param ntrees Integer. Number of trees in the isolation forest. Defaults to 100.
#' @return A logical vector. TRUE indicates an anomaly.
#' @export
detect_anomalies_iforest <- function(data, threshold = 0.7, ntrees = 100L) {
  if (!requireNamespace("isotree", quietly = TRUE)) {
    stop(
      "Package 'isotree' is required for Isolation Forest detection. ",
      "Install it with: install.packages('isotree')",
      call. = FALSE
    )
  }

  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("Input must be a data frame or matrix.", call. = FALSE)
  }

  # Select only numeric columns
  if (is.data.frame(data)) {
    numeric_cols <- sapply(data, is.numeric)
    if (sum(numeric_cols) == 0) {
      stop("No numeric columns found in data.", call. = FALSE)
    }
    data <- data[, numeric_cols, drop = FALSE]
  }

  if (nrow(data) < 10) {
    warning("Fewer than 10 observations; Isolation Forest may be unreliable.")
    return(rep(FALSE, nrow(data)))
  }

  # Remove rows with NA values for model fitting
  complete_rows <- stats::complete.cases(data)
  scores <- rep(NA_real_, nrow(data))

  if (sum(complete_rows) < 10) {
    warning("Fewer than 10 complete observations after removing NAs.")
    return(rep(FALSE, nrow(data)))
  }

  model <- isotree::isolation.forest(
    data[complete_rows, , drop = FALSE],
    ntrees = ntrees,
    nthreads = 1L
  )

  scores[complete_rows] <- predict(model, data[complete_rows, , drop = FALSE])

  is_anomaly <- !is.na(scores) & scores > threshold
  is_anomaly
}

#' Detect anomalies using DBSCAN clustering
#'
#' Uses DBSCAN density-based clustering to identify noise points
#' (cluster label 0) as anomalies.
#'
#' @param data A data frame or matrix of numeric features.
#' @param eps Numeric. The epsilon neighborhood radius for DBSCAN. Defaults to 0.5.
#' @param min_pts Integer. Minimum number of points to form a dense region.
#'   Defaults to 5.
#' @param scale Logical. Whether to scale features before clustering. Defaults to TRUE.
#' @return A logical vector. TRUE indicates an anomaly (noise point).
#' @export
detect_anomalies_dbscan <- function(data, eps = 0.5, min_pts = 5L, scale = TRUE) {
  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("Input must be a data frame or matrix.", call. = FALSE)
  }

  # Select only numeric columns
  if (is.data.frame(data)) {
    numeric_cols <- sapply(data, is.numeric)
    if (sum(numeric_cols) == 0) {
      stop("No numeric columns found in data.", call. = FALSE)
    }
    data <- data[, numeric_cols, drop = FALSE]
  }

  # Handle NAs
  complete_rows <- stats::complete.cases(data)
  cluster_labels <- rep(NA_integer_, nrow(data))

  if (sum(complete_rows) < min_pts) {
    warning("Fewer complete observations than min_pts; all points treated as noise.")
    return(rep(TRUE, nrow(data)))
  }

  data_clean <- data[complete_rows, , drop = FALSE]

  if (scale) {
    data_clean <- scale(data_clean)
    # Replace NaN from zero-variance columns with 0
    data_clean[is.nan(data_clean)] <- 0
  }

  result <- dbscan::dbscan(data_clean, eps = eps, minPts = min_pts)
  cluster_labels[complete_rows] <- result$cluster

  # Noise points have cluster label 0
  is_anomaly <- !is.na(cluster_labels) & cluster_labels == 0
  is_anomaly
}

#' Run ensemble anomaly detection
#'
#' Combines multiple anomaly detection methods and flags records
#' that are identified as anomalous by at least a specified number of methods.
#'
#' @param trade_data A tibble of preprocessed trade data.
#' @param value_col Character. Column name for univariate methods. Defaults to "declared_value".
#' @param feature_cols Character vector. Column names for multivariate methods.
#'   Defaults to c("declared_value", "weight_kg").
#' @param min_votes Integer. Minimum number of methods that must flag a record
#'   for it to be considered anomalous. Defaults to 2.
#' @return The input tibble with additional columns for each method and
#'   an `is_anomaly` consensus column.
#' @keywords internal
run_ensemble_detection <- function(trade_data,
                                   value_col = "declared_value",
                                   feature_cols = c("declared_value", "weight_kg"),
                                   min_votes = 2L) {

  trade_data$anomaly_iqr <- detect_anomalies_iqr(trade_data[[value_col]])
  trade_data$anomaly_zscore <- detect_anomalies_zscore(trade_data[[value_col]])
  trade_data$anomaly_dbscan <- detect_anomalies_dbscan(
    trade_data[, feature_cols, drop = FALSE]
  )

  vote_cols <- c("anomaly_iqr", "anomaly_zscore", "anomaly_dbscan")
  trade_data$anomaly_votes <- rowSums(trade_data[, vote_cols], na.rm = TRUE)
  trade_data$is_anomaly <- trade_data$anomaly_votes >= min_votes

  trade_data
}
