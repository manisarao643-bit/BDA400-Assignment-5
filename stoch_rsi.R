# BDA400 Assignment 5 - Stochastic RSI (StochRSI)
# Follows the handout pseudocode: normalize RSI using its minimum and maximum,
# smooth normalized values with k_period for %K, then smooth %K with d_period for %D.
# Source rsi.R and sma.R before calling this function.
stoch_rsi <- function(data, period, k_period, d_period) {
  periods <- c(period, k_period, d_period)
  if (any(!is.finite(periods)) || any(periods < 1) ||
      any(periods != as.integer(periods))) {
    stop("period, k_period, and d_period must be positive integers")
  }
  rsi_values <- rsi(data, as.integer(period))
  valid_positions <- which(is.finite(rsi_values))
  k_line <- rep(NA_real_, length(rsi_values))
  d_line <- rep(NA_real_, length(rsi_values))
  if (length(valid_positions) > 0) {
    valid_rsi <- rsi_values[valid_positions]
    min_rsi <- min(valid_rsi)
    max_rsi <- max(valid_rsi)
    if (max_rsi == min_rsi) {
      k_values <- rep(0.5, length(valid_rsi))
    } else {
      k_values <- (valid_rsi - min_rsi) / (max_rsi - min_rsi)
    }
    if (length(k_values) >= k_period) {
      k_smoothed <- sma(k_values, as.integer(k_period))
      k_target <- valid_positions[as.integer(k_period):length(valid_positions)]
      k_line[k_target] <- k_smoothed
    }
    k_positions <- which(is.finite(k_line))
    if (length(k_positions) >= d_period) {
      d_values <- sma(k_line[k_positions], as.integer(d_period))
      d_target <- k_positions[as.integer(d_period):length(k_positions)]
      d_line[d_target] <- d_values
    }
  }
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
