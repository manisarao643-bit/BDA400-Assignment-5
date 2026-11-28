# BDA400 Assignment 5 – Technical Analysis using R (Development Phase)

**Student:** Gagandeep Singh  
**Course:** BDA400 – Data Science Tools and Techniques  
**Assignment value:** 15%

## Contents
- `R/indicators/`: nine separate base-R indicator implementations.
- `run_analysis.R`: downloads portfolio OHLCV data and calculates indicators.
- `portfolio.txt`: portfolio carried forward from the previous project (AAPL, MSFT, GOOGL, AMZN, NVDA).
- `tests/test_indicators.R`: deterministic checks for the nine functions.
- `documentation/`: explanation report and cover page.
- `output/`: generated CSV and RDS files (created when the analysis runs).

## Requirements
R (4.0 or later recommended). The indicator functions use base R only. The integrated Yahoo Finance data downloader uses `quantmod` (and its dependency `zoo`) solely to retrieve and index market data. No technical-indicator package is used to calculate the assignment indicators.

## Run the tests
Open RStudio with this folder as the working directory, then run:

```r
source("tests/test_indicators.R")
```

The tests use fixed sample values and do not require an internet connection.

## Run the portfolio analysis
Run:

```r
source("run_analysis.R")
```

The script reads one ticker per line from `portfolio.txt`, retrieves approximately one year of daily Yahoo Finance OHLCV data, builds a data frame for each ticker, calculates the indicators, and writes. It also defines `filter_stock_data()` for date/price/signal filters and `resample_ohlcv()` for weekly or monthly OHLCV bars:
- `output/<TICKER>_technical_analysis.csv`
- `output/portfolio_summary.csv`
- `output/technical_analysis_data.rds`

An internet connection is required for the download. If Yahoo Finance does not return data for a ticker, the script reports it and continues with the remaining symbols.

## Functions
`sma(data, period)`, `ema(data, period)`, `macd(data, short_period, long_period, signal_period)`, `stdev(data)`, `linreg(regressionSource, regressionLength, regressionOffset)`, `rsi(data, period)`, `stoch_rsi(data, period, k_period, d_period)`, `crossover(arr1, arr2)`, and `crossunder(arr1, arr2)`.

## Notes on definitions
- SMA returns one value per complete rolling window.
- EMA is initialized with the first observation, exactly as the assignment pseudocode specifies.
- `stdev()` uses population standard deviation (divide by n), matching page 8 of the handout.
- RSI uses Wilder smoothing and returns leading `NA` values until an RSI can be calculated.
- StochRSI normalizes valid RSI values using their minimum and maximum, then smooths %K and %D with SMA, following the supplied pseudocode.
- `crossover()` returns `Up`, `Down`, or `None`; `crossunder()` returns `True`, `False`, or initial `None`, matching the handout's separate pseudocode descriptions.
- The sample trading rule is illustrative only: MACD upward crossover with RSI below 70 = BUY; MACD downward crossunder with RSI above 30 = SELL; otherwise HOLD. It is not investment advice.

## Repository
Add the `Assignment5` folder to the existing course repository and commit the files. Repository URL supplied in the prior project conversation: https://github.com/manisarao643-bit/markdown-buddy-gagandeep-singh
