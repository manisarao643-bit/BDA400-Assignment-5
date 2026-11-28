# BDA400 Assignment 5 - Automated tests (base R only)
root <- normalizePath(".", winslash = "/", mustWork = TRUE)
files <- c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
           "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")
for (f in files) source(file.path("R", "indicators", f))

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(paste("TEST FAILED:", message))
  cat("PASS:", message, "\n")
}
near <- function(x, y, tol = 1e-8) isTRUE(all.equal(x, y, tolerance = tol))

x <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
check(near(sma(x, 3), c(12.3333333333, 15.6666666667, 17.6666666667,
                       20, 21.6666666667, 23.6666666667, 23.3333333333)),
      "SMA returns correct rolling means")
check(length(ema(x, 3)) == length(x), "EMA output length matches input")
check(near(ema(c(10, 12, 14), 3), c(10, 11, 12.5)),
      "EMA follows the specified recursive formula")
m <- macd(x, 3, 5, 2)
check(all(c("macd_line", "signal_line", "histogram") %in% names(m)),
      "MACD returns three named components")
check(near(m$histogram, m$macd_line - m$signal_line),
      "MACD histogram equals MACD minus signal")
check(near(stdev(c(2, 4, 4, 4, 5, 5, 7, 9)), 2),
      "Population standard deviation matches page 8 formula")
lr <- linreg(c(2, 4, 6, 8, 10), 5, 0)
check(near(lr$slope, 2) && near(lr$intercept, 0),
      "Linear regression slope and intercept are correct")
check(near(lr$predicted_values, c(2, 4, 6, 8, 10)),
      "Linear regression predictions are correct")
r <- rsi(c(1, 2, 3, 2, 4, 3, 5, 6), 3)
check(length(r) == 8 && all(is.na(r[1:3])) && all(r[4:8] >= 0 & r[4:8] <= 100),
      "RSI has expected length, leading NAs, and 0-100 range")
sr <- stoch_rsi(c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62,
                  67, 64, 70, 68, 72, 69, 75, 73, 78, 76), 5, 3, 3)
check(all(c("k_line", "d_line") %in% names(sr)),
      "StochRSI returns %K and %D components")
check(any(is.finite(sr$k_line)) && any(is.finite(sr$d_line)),
      "StochRSI produces valid %K and %D observations")
a <- c(1, 2, 3, 2, 1)
b <- c(2, 2, 2, 2, 2)
check(identical(crossover(a, b), c("None", "None", "Up", "None", "Down")),
      "Crossover identifies upward and downward crossings")
check(identical(crossunder(a, b), c("None", "False", "False", "False", "True")),
      "Crossunder returns True only on a crossing from above to below")
check(inherits(try(sma(1:2, 3), silent = TRUE), "try-error"),
      "SMA rejects a period longer than its data")
check(inherits(try(crossover(1:3, 1:2), silent = TRUE), "try-error"),
      "Crossover rejects arrays of unequal length")
cat("\nAll Assignment 5 tests completed successfully.\n")
