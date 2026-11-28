# BDA400 Assignment 5 - Relative Strength Index (RSI)
# Wilder smoothing; output is the same length as data, with leading NA values.
rsi <- function(data, period) {
  if (!is.numeric(data) || length(data) < 2 || any(!is.finite(data))) {
    stop("data must be a finite numeric vector with at least two values")
  }
  if (length(period) != 1 || is.na(period) || period < 1 ||
      period != as.integer(period)) {
    stop("period must be a positive integer")
  }
  period <- as.integer(period)
  if (length(data) <= period) {
    stop("data must contain more than period observations")
  }
  diff_values <- diff(data)
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)
  avg_gain <- sum(gains[seq_len(period)]) / period
  avg_loss <- sum(losses[seq_len(period)]) / period
  rsi_values <- rep(NA_real_, length(data))
  for (i in seq.int(period + 1, length(data))) {
    if (i > period + 1) {
      change_index <- i - 1
      avg_gain <- (avg_gain * (period - 1) + gains[change_index]) / period
      avg_loss <- (avg_loss * (period - 1) + losses[change_index]) / period
    }
    if (avg_loss == 0 && avg_gain == 0) {
      rsi_values[i] <- 50
    } else if (avg_loss == 0) {
      rsi_values[i] <- 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }
  return(rsi_values)
}
