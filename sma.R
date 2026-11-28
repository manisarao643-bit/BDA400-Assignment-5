# BDA400 Assignment 5 - Simple Moving Average (SMA)
# Base R only. Returns n - period + 1 complete-window averages.
sma <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0 || any(!is.finite(data))) {
    stop("data must be a non-empty numeric vector containing finite values")
  }
  if (length(period) != 1 || is.na(period) || period < 1 ||
      period != as.integer(period)) {
    stop("period must be a positive integer")
  }
  period <- as.integer(period)
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }
  sma_values <- numeric(length(data) - period + 1)
  for (i in seq_len(length(sma_values))) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }
  return(sma_values)
}
