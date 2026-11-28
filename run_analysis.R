# BDA400 Assignment 5 - Integrated Stock Technical Analysis
# Indicator calculations are implemented in base R in R/indicators/.
# quantmod is used only to retrieve Yahoo Finance OHLCV data, consistent with Assignment 2.
source_dir <- file.path("R", "indicators")
indicator_files <- c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
                     "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")
for (f in indicator_files) source(file.path(source_dir, f))

if (!requireNamespace("quantmod", quietly = TRUE)) {
  install.packages("quantmod", repos = "https://cloud.r-project.org")
}
if (!requireNamespace("quantmod", quietly = TRUE)) {
  stop("Package quantmod is required for Yahoo Finance data retrieval.")
}

load_stock_data <- function(file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to = Sys.Date()) {
  if (!file.exists(file)) stop("Cannot find portfolio.txt in the working directory.")
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- unique(symbols[nzchar(symbols) & !grepl("^#", symbols)])
  if (length(symbols) == 0) stop("portfolio.txt contains no ticker symbols.")
  stock_data <- list()
  failed_symbols <- character(0)
  for (symbol in symbols) {
    message("Downloading ", symbol, "...")
    raw <- tryCatch(
      quantmod::getSymbols(symbol, src = "yahoo", from = from, to = to,
                           auto.assign = FALSE),
      error = function(e) {
        message("Download failed for ", symbol, ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(raw) || NROW(raw) == 0) {
      failed_symbols <- c(failed_symbols, symbol)
    } else {
      stock_data[[symbol]] <- data.frame(
        Date = as.Date(zoo::index(raw)),
        Open = as.numeric(quantmod::Op(raw)),
        High = as.numeric(quantmod::Hi(raw)),
        Low = as.numeric(quantmod::Lo(raw)),
        Close = as.numeric(quantmod::Cl(raw)),
        Volume = as.numeric(quantmod::Vo(raw)),
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(failed_symbols)) warning("No data for: ",
                                      paste(failed_symbols, collapse = ", "))
  if (!length(stock_data)) stop("No stock data was retrieved.")
  attr(stock_data, "failed_symbols") <- failed_symbols
  stock_data
}

# Optional date/price/signal filtering (base R).
filter_stock_data <- function(stock_df, start_date = NULL, end_date = NULL,
                              min_close = NULL, max_close = NULL,
                              trade_signal = NULL) {
  keep <- rep(TRUE, nrow(stock_df))
  if (!is.null(start_date)) keep <- keep & stock_df$Date >= as.Date(start_date)
  if (!is.null(end_date)) keep <- keep & stock_df$Date <= as.Date(end_date)
  if (!is.null(min_close)) keep <- keep & stock_df$Close >= min_close
  if (!is.null(max_close)) keep <- keep & stock_df$Close <= max_close
  if (!is.null(trade_signal) && "Trade_Signal" %in% names(stock_df)) {
    keep <- keep & stock_df$Trade_Signal %in% trade_signal
  }
  stock_df[keep, , drop = FALSE]
}

# Optional OHLCV resampling to weekly or monthly bars (base R).
resample_ohlcv <- function(stock_df, timeframe = c("weekly", "monthly")) {
  timeframe <- match.arg(timeframe)
  if (timeframe == "weekly") {
    group_id <- format(as.Date(stock_df$Date), "%Y-%U")
  } else {
    group_id <- format(as.Date(stock_df$Date), "%Y-%m")
  }
  groups <- split(stock_df, group_id)
  result <- do.call(rbind, lapply(groups, function(d) {
    data.frame(
      Date = max(as.Date(d$Date)),
      Open = d$Open[1],
      High = max(d$High, na.rm = TRUE),
      Low = min(d$Low, na.rm = TRUE),
      Close = tail(d$Close, 1),
      Volume = sum(d$Volume, na.rm = TRUE)
    )
  }))
  rownames(result) <- NULL
  result
}

add_indicators <- function(stock_df) {
  if (!all(c("Date", "Open", "High", "Low", "Close", "Volume") %in%
           names(stock_df))) {
    stop("Input data must contain Date, Open, High, Low, Close, and Volume.")
  }
  stock_df <- stock_df[order(stock_df$Date), ]
  close <- stock_df$Close
  stock_df$SMA_20 <- c(rep(NA_real_, min(19, length(close))),
                       if (length(close) >= 20) sma(close, 20) else numeric(0))
  stock_df$EMA_12 <- ema(close, 12)
  stock_df$EMA_26 <- ema(close, 26)
  m <- macd(close, 12, 26, 9)
  stock_df$MACD <- m$macd_line
  stock_df$MACD_Signal <- m$signal_line
  stock_df$MACD_Histogram <- m$histogram
  stock_df$RSI_14 <- rsi(close, 14)
  stock_df$StochRSI_K <- stoch_rsi(close, 14, 3, 3)$k_line
  stock_df$StochRSI_D <- stoch_rsi(close, 14, 3, 3)$d_line
  stock_df$Rolling_SD_20 <- c(rep(NA_real_, min(19, length(close))),
    if (length(close) >= 20) {
      vapply(seq_len(length(close) - 19),
             function(i) stdev(close[i:(i + 19)]), numeric(1))
    } else numeric(0))
  stock_df$MACD_Cross <- crossover(m$macd_line, m$signal_line)
  stock_df$MACD_Crossunder <- crossunder(m$macd_line, m$signal_line)
  stock_df$Trade_Signal <- ifelse(stock_df$MACD_Cross == "Up" &
                                  stock_df$RSI_14 < 70, "BUY",
                           ifelse(stock_df$MACD_Crossunder == "True" &
                                  stock_df$RSI_14 > 30, "SELL", "HOLD"))
  stock_df
}

# Run the analysis and save one processed data frame per ticker.
stock_data <- load_stock_data()
processed_data <- lapply(stock_data, add_indicators)
dir.create("output", showWarnings = FALSE)
saveRDS(processed_data, file = file.path("output", "technical_analysis_data.rds"))
for (symbol in names(processed_data)) {
  write.csv(processed_data[[symbol]],
            file = file.path("output", paste0(symbol, "_technical_analysis.csv")),
            row.names = FALSE)
}
summary_table <- do.call(rbind, lapply(names(processed_data), function(symbol) {
  x <- processed_data[[symbol]]
  data.frame(
    Symbol = symbol,
    Observations = nrow(x),
    Latest_Close = tail(x$Close, 1),
    Latest_SMA20 = tail(x$SMA_20[is.finite(x$SMA_20)], 1),
    Latest_RSI14 = tail(x$RSI_14[is.finite(x$RSI_14)], 1),
    Latest_MACD = tail(x$MACD, 1),
    Latest_Signal = tail(x$MACD_Signal, 1),
    Latest_Trade_Signal = tail(x$Trade_Signal, 1)
  )
}))
write.csv(summary_table, file.path("output", "portfolio_summary.csv"),
          row.names = FALSE)
print(summary_table)
