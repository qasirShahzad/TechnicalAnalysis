# ==============================================================================
# BDA400 / Data Science Tools and Techniques — Assignment 2
# Technical Analysis using R, Preliminary Stage (5%)
#
# Student Name : Qasir Shahzad
# Student ID   : 664432743
# Institution  : CDI College
# File         : Assignment_2/stock_data_stats.R
# Purpose      : load_stock_data() and calculate_statistics() for portfolio.txt
# ==============================================================================

suppressPackageStartupMessages({
  library(quantmod)
  library(TTR)
  library(zoo)
})

#' Compute statistical mode (most frequent rounded price bin) for a numeric vector
get_price_mode <- function(values, digits = 0) {
  clean <- values[!is.na(values)]
  if (length(clean) == 0) return(NA_real_)
  binned <- round(clean, digits = digits)
  counts <- table(binned)
  as.numeric(names(counts)[which.max(counts)])
}

#' Step 5: Read stock symbols from portfolio.txt and import 2024 Yahoo Finance
#' OHLCV market data into separate data frames (one per symbol).
load_stock_data <- function(portfolio_path = "portfolio.txt",
                            from_date = "2024-01-01",
                            to_date = "2024-12-31") {
  if (!file.exists(portfolio_path)) {
    stop(sprintf("Portfolio file '%s' was not found.", portfolio_path))
  }

  lines   <- readLines(portfolio_path, warn = FALSE)
  tickers <- toupper(trimws(lines))
  tickers <- tickers[nzchar(tickers) & !grepl("^#", tickers)]
  if (length(tickers) == 0) stop("No ticker symbols found in portfolio.txt.")

  portfolio_dfs <- list()

  for (tk in tickers) {
    cat(sprintf("Importing %-5s historical OHLCV from Yahoo Finance (%s to %s)...\n",
                tk, from_date, to_date))
    xt <- tryCatch(
      suppressWarnings(
        quantmod::getSymbols(
          Symbols     = tk,
          src         = "yahoo",
          from        = as.Date(from_date),
          to          = as.Date(to_date) + 1,
          auto.assign = FALSE
        )
      ),
      error = function(e) {
        warning(sprintf("Could not retrieve %s: %s", tk, e$message))
        NULL
      }
    )

    if (!is.null(xt) && nrow(xt) > 0) {
      df <- data.frame(
        Symbol   = tk,
        Date     = as.Date(zoo::index(xt)),
        Open     = round(as.numeric(xt[, 1]), 2),
        High     = round(as.numeric(xt[, 2]), 2),
        Low      = round(as.numeric(xt[, 3]), 2),
        Close    = round(as.numeric(xt[, 4]), 2),
        Volume   = as.numeric(xt[, 5]),
        Adjusted = round(as.numeric(xt[, 6]), 2),
        stringsAsFactors = FALSE
      )
      df <- df[!is.na(df$Close), ]
      # Compute 10-day and 30-day Simple Moving Averages
      df$SMA_10 <- round(as.numeric(TTR::SMA(df$Close, n = 10)), 2)
      df$SMA_30 <- round(as.numeric(TTR::SMA(df$Close, n = 30)), 2)

      portfolio_dfs[[tk]] <- df
    }
  }

  return(portfolio_dfs)
}

#' Step 6: Compute Moving Average, Mean, Mode, Median, Standard Deviation,
#' range, and 2024 period return for a single stock data frame.
calculate_statistics <- function(stock_df, short_ma = 10, long_ma = 30) {
  if (!is.data.frame(stock_df) || !("Close" %in% names(stock_df))) {
    stop("Expected a stock data.frame containing a 'Close' column.")
  }

  px     <- stock_df$Close
  sma_s  <- as.numeric(TTR::SMA(px, n = short_ma))
  sma_l  <- as.numeric(TTR::SMA(px, n = long_ma))
  ret    <- (px[length(px)] / px[1] - 1) * 100

  list(
    Symbol            = stock_df$Symbol[1],
    Trading_Days      = nrow(stock_df),
    Start_Date        = as.character(min(stock_df$Date)),
    End_Date          = as.character(max(stock_df$Date)),
    Last_Close        = round(px[length(px)], 2),
    Mean_Close        = round(mean(px, na.rm = TRUE), 2),
    Median_Close      = round(stats::median(px, na.rm = TRUE), 2),
    Mode_Close        = get_price_mode(px, digits = 0),
    Std_Dev_Close     = round(stats::sd(px, na.rm = TRUE), 2),
    Latest_SMA_10     = round(utils::tail(sma_s[!is.na(sma_s)], 1), 2),
    Latest_SMA_30     = round(utils::tail(sma_l[!is.na(sma_l)], 1), 2),
    Period_Low        = round(min(stock_df$Low, na.rm = TRUE), 2),
    Period_High       = round(max(stock_df$High, na.rm = TRUE), 2),
    Avg_Daily_Volume  = round(mean(stock_df$Volume, na.rm = TRUE), 0),
    Return_2024_Pct   = round(ret, 2)
  )
}

#' Compute statistics across all loaded symbols and return list + summary table
summarize_portfolio_stats <- function(stock_list) {
  by_sym  <- lapply(stock_list, calculate_statistics)
  summary <- do.call(rbind, lapply(by_sym, as.data.frame, stringsAsFactors = FALSE))
  rownames(summary) <- NULL
  list(by_symbol = by_sym, table = summary)
}
